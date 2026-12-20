{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | File-log kernel witnesses.
module Axioma.Protocol.Bus
  ( busTopic,
  )
where

import Axioma.Protocol.Bus.Codec (codecTopic)
import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Circuit.Post (OPost (..), Post (..))
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (foldM, when)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import Data.Word (Word64)
import FreeAgent.Bus
import FreeAgent.Bus.Log
import FreeAgent.Bus.State
import System.Directory (removePathForcibly)
import System.FileLock (SharedExclusive (..))
import System.FilePath ((</>))
import System.Posix.Types (CPid)
import System.Timeout (timeout)

commitOne :: FilePath -> Stamper UTCTime -> OBusPost -> IO (Stamper UTCTime, BPost')
commitOne root state open = runK (step (commitPost root)) (state, open)

-- ---------------------------------------------------------------------------
-- Bus storage kernel witnesses: scripted legs, pure transitions, mutations
-- ---------------------------------------------------------------------------

newtype Script s a = Script {runScript :: s -> (a, s)}

instance Functor (Script s) where
  fmap f (Script g) = Script $ \s -> let (a, s') = g s in (f a, s')

instance Applicative (Script s) where
  pure a = Script $ \s -> (a, s)
  Script f <*> Script x =
    Script $ \s ->
      let (g, s1) = f s
          (a, s2) = x s1
       in (g a, s2)

instance Monad (Script s) where
  Script x >>= f =
    Script $ \s ->
      let (a, s1) = x s
       in runScript (f a) s1

scriptModify :: (s -> s) -> Script s ()
scriptModify f = Script $ \s -> ((), f s)

data LogTestWorld = LogTestWorld
  { ltwFiles :: Map.Map FilePath BS.ByteString,
    ltwLockOutcomes :: [Maybe String],
    ltwLocked :: Maybe String,
    ltwOps :: [String],
    ltwMicros :: Word64,
    ltwMicrosStep :: Word64,
    ltwDelays :: [Word],
    ltwClock :: UTCTime
  }

recordLogOp :: String -> Script LogTestWorld ()
recordLogOp op = scriptModify $ \w -> w {ltwOps = op : ltwOps w}

logTestLegs :: LogLegs (Script LogTestWorld) String
logTestLegs =
  LogLegs
    { logCreateDirectory = \root -> recordLogOp ("mkdir:" <> root),
      logTryLock = \_path -> Script $ \w ->
        case ltwLockOutcomes w of
          (outcome : rest) ->
            let recorded = case outcome of
                  Just handle -> "lock:" <> handle
                  Nothing -> "busy"
                locked = case outcome of
                  Just handle -> Just handle
                  Nothing -> ltwLocked w
             in (outcome, w {ltwLockOutcomes = rest, ltwLocked = locked, ltwOps = recorded : ltwOps w})
          [] ->
            let handle = "lock-default"
             in (Just handle, w {ltwLocked = Just handle, ltwOps = ("lock:" <> handle) : ltwOps w}),
      logUnlock = \handle ->
        scriptModify $ \w -> w {ltwLocked = Nothing, ltwOps = ("unlock:" <> handle) : ltwOps w},
      logMonotonicNanos =
        Script $ \w -> (ltwMicros w, w {ltwMicros = ltwMicros w + ltwMicrosStep w}),
      logDelayMicros = \micros ->
        scriptModify $ \w ->
          w
            { ltwDelays = micros : ltwDelays w,
              ltwOps = ("delay:" <> show micros) : ltwOps w
            },
      logClock = Script $ \w -> (ltwClock w, w),
      logFileExists = \path -> Script $ \w -> (Map.member path (ltwFiles w), w),
      logFileSize = \path ->
        Script $ \w ->
          (toInteger (BS.length (Map.findWithDefault BS.empty path (ltwFiles w))), w),
      logReadFile = \path ->
        Script $ \w ->
          ( Map.findWithDefault BS.empty path (ltwFiles w),
            w {ltwOps = ("read:" <> path) : ltwOps w}
          ),
      logReadFrom = \path offset ->
        Script $ \w ->
          let bytes = Map.findWithDefault BS.empty path (ltwFiles w)
              start = fromIntegral offset :: Int
              out =
                if offset > fromIntegral (BS.length bytes)
                  then BS.empty
                  else BS.drop start bytes
           in (out, w {ltwOps = ("readFrom:" <> path <> "@" <> show offset) : ltwOps w}),
      logTouchFile = \path ->
        scriptModify $ \w ->
          w
            { ltwFiles = Map.insertWith (\_ old -> old) path BS.empty (ltwFiles w),
              ltwOps = ("touch:" <> path) : ltwOps w
            },
      logAppendFile = \path bytes ->
        scriptModify $ \w ->
          let old = Map.findWithDefault BS.empty path (ltwFiles w)
           in w
                { ltwFiles = Map.insert path (old <> bytes) (ltwFiles w),
                  ltwOps = ("append:" <> path) : ltwOps w
                }
    }

data StateTestWorld = StateTestWorld
  { stwFiles :: Map.Map FilePath Text,
    stwLockOutcomes :: [Maybe String],
    stwLocked :: Maybe String,
    stwOps :: [String],
    stwDelays :: [Int],
    stwViolations :: [String]
  }

recordStateOp :: String -> Script StateTestWorld ()
recordStateOp op = scriptModify $ \w -> w {stwOps = op : stwOps w}

stateTestLegs :: StateLegs (Script StateTestWorld) String
stateTestLegs =
  StateLegs
    { stateCreateDirectory = \root -> recordStateOp ("mkdir:" <> root),
      stateTryLock = \_path _mode -> Script $ \w ->
        case stwLockOutcomes w of
          (outcome : rest) ->
            let recorded = case outcome of
                  Just handle -> "lock:" <> handle
                  Nothing -> "busy"
                locked = case outcome of
                  Just handle -> Just handle
                  Nothing -> stwLocked w
             in (outcome, w {stwLockOutcomes = rest, stwLocked = locked, stwOps = recorded : stwOps w})
          [] ->
            let handle = "lock-default"
             in (Just handle, w {stwLocked = Just handle, stwOps = ("lock:" <> handle) : stwOps w}),
      stateUnlock = \handle ->
        scriptModify $ \w ->
          let held = stwLocked w == Just handle
              violations =
                if held
                  then stwViolations w
                  else stwViolations w <> ["unlock without held lock"]
           in w
                { stwLocked = if held then Nothing else stwLocked w,
                  stwOps = ("unlock:" <> handle) : stwOps w,
                  stwViolations = violations
                },
      stateDelayMicros = \micros ->
        scriptModify $ \w ->
          w
            { stwDelays = micros : stwDelays w,
              stwOps = ("delay:" <> show micros) : stwOps w
            },
      stateFileExists = \path -> Script $ \w -> (Map.member path (stwFiles w), w),
      stateReadFile = \path ->
        Script $ \w ->
          let violations =
                if stwLocked w == Nothing
                  then stwViolations w <> ["read without lock"]
                  else stwViolations w
           in ( Map.findWithDefault "" path (stwFiles w),
                w {stwOps = "read" : stwOps w, stwViolations = violations}
              ),
      stateWriteFile = \path content ->
        Script $ \w ->
          let violations =
                if stwLocked w == Nothing
                  then stwViolations w <> ["write without lock"]
                  else stwViolations w
           in ( (),
                w
                  { stwFiles = Map.insert path content (stwFiles w),
                    stwOps = "write" : stwOps w,
                    stwViolations = violations
                  }
              )
    }

fixedClock :: UTCTime
fixedClock = UTCTime (fromGregorian 2026 12 20) 0

logOffsetWitness :: (UTCTime -> Stamper UTCTime -> BS.ByteString -> OBusPost -> Either StamperError LogCommit) -> Bool
logOffsetWitness plan =
  case loadStamper BS.empty of
    Left _ -> False
    Right initial ->
      let open1 = OPost ["alice"] ["seat"] [] "one"
          open2 = OPost ["bob"] ["seat"] [] "two"
       in case plan fixedClock initial BS.empty open1 of
            Left _ -> False
            Right first ->
              let bytes1 = logCommittedBytes first
                  s1 = logCommittedStamper first
                  ok1 =
                    stamperOffset s1 == fromIntegral (BS.length bytes1)
                      && node (snd (logCommittedPost first)) == 0
                      && decodeRow (TE.decodeUtf8 bytes1) == Right (logCommittedPost first)
               in case plan fixedClock s1 BS.empty open2 of
                    Left _ -> False
                    Right second ->
                      let bytes2 = logCommittedBytes second
                          s2 = logCommittedStamper second
                       in ok1
                            && stamperOffset s2 == fromIntegral (BS.length (bytes1 <> bytes2))
                            && node (snd (logCommittedPost second)) == 1
                            && decodeRow (TE.decodeUtf8 bytes2) == Right (logCommittedPost second)

mutantAppendWithoutOffset :: UTCTime -> Stamper UTCTime -> BS.ByteString -> OBusPost -> Either StamperError LogCommit
mutantAppendWithoutOffset now state tailBytes open =
  case planLogCommit now state tailBytes open of
    Left err -> Left err
    Right plan ->
      Right plan {logCommittedStamper = (logCommittedStamper plan) {stamperOffset = stamperOffset state}}

logLockTimeoutWitness :: (Word64 -> Word -> Word64 -> LogLockDecision) -> Bool
logLockTimeoutWitness decide =
  decide 0 1_000 10_000_000_000 == LogTimedOut
    && decide 0 1_000 9_999_999_999 == LogWait 1 2_000
    && decide 0 40_000 0 == LogWait 40_000 50_000
    && decide 0 50_000 9_990_000_000 == LogWait 10_000 50_000

mutantLogTimeoutSpin :: Word64 -> Word -> Word64 -> LogLockDecision
mutantLogTimeoutSpin _ delay _ = LogWait delay (min 50_000 (delay * 2))

logScriptedLockWitness :: Bool
logScriptedLockWitness =
  let world = LogTestWorld Map.empty [Nothing, Just "lock-1"] Nothing [] 0 1_000 [] fixedClock
      action = withLogLockLegs logTestLegs "/script.lock" $ \channel -> do
        recordLogOp ("action:" <> fromMaybe "none" (logLockHandle channel))
        pure (logLockHandle channel)
      (result, final) = runScript action world
   in case result of
        Right (Just "lock-1") ->
          ltwLocked final == Nothing
            && reverse (ltwOps final) == ["busy", "delay:1000", "lock:lock-1", "action:lock-1", "unlock:lock-1"]
            && reverse (ltwDelays final) == [1000]
        _ -> False

logScriptedTimeoutWitness :: Bool
logScriptedTimeoutWitness =
  let world = LogTestWorld Map.empty (replicate 10 Nothing) Nothing [] 0 3_000_000_000 [] fixedClock
      action = withLogLockLegs logTestLegs "/script.lock" $ \_channel -> do
        recordLogOp "unexpected-action"
        pure ()
      (result, final) = runScript action world
   in case result of
        Left (LogLockTimeout lockPath) ->
          lockPath == "/script.lock"
            && ltwLocked final == Nothing
            && not ("unexpected-action" `elem` ltwOps final)
            && reverse (ltwDelays final) == [1000, 2000, 4000]
        _ -> False

logScriptedCommitWitness :: Bool
logScriptedCommitWitness =
  case loadStamper BS.empty of
    Left _ -> False
    Right initial ->
      let root = "/script-bus"
          path = logPath root
          world = LogTestWorld Map.empty [] Nothing [] 0 1_000 [] fixedClock
          action = do
            first <- commitFileWith logTestLegs root (initial, OPost ["alice"] ["seat"] [] "one")
            case first of
              Right (Right (s1, p1)) -> do
                second <- commitFileWith logTestLegs root (s1, OPost ["bob"] ["seat"] [] "two")
                pure $ case second of
                  Right (Right (s2, p2)) -> Just (s1, p1, s2, p2)
                  _ -> Nothing
              _ -> pure Nothing
          (result, final) = runScript action world
       in case result of
            Just (s1, p1, s2, p2) ->
              let content = Map.findWithDefault BS.empty path (ltwFiles final)
               in stamperOffset s1 > 0
                    && stamperOffset s2 == fromIntegral (BS.length content)
                    && decodeLogStrict (TE.decodeUtf8 content) == Right [p1, p2]
                    && ltwLocked final == Nothing
                    && length (filter (== "unlock:lock-default") (ltwOps final)) == 2
            Nothing -> False

stateLockTimeoutWitness :: (Int -> StateLockDecision) -> Bool
stateLockTimeoutWitness decide =
  decide stateLockMaxAttempts == StateWait (stateLockMaxAttempts - 1) stateLockRetryMicros
    && decide 1 == StateWait 0 stateLockRetryMicros
    && decide 0 == StateTimedOut

mutantStateTimeoutSpin :: Int -> StateLockDecision
mutantStateTimeoutSpin remaining = StateWait (remaining - 1) stateLockRetryMicros

stateScriptedLockWitness :: Bool
stateScriptedLockWitness =
  let root = "/script-state"
      world = StateTestWorld Map.empty [Nothing, Just "lock-1"] Nothing [] [] []
      action = withStateLockLegs stateTestLegs root Exclusive $ \channel -> do
        recordStateOp ("action:" <> fromMaybe "none" (stateLockHandle channel))
        pure (stateLockHandle channel)
      (result, final) = runScript action world
   in case result of
        Right (Just "lock-1") ->
          stwLocked final == Nothing
            && stwViolations final == []
            && reverse (stwOps final) == ["mkdir:" <> root, "busy", "delay:500", "lock:lock-1", "action:lock-1", "unlock:lock-1"]
            && reverse (stwDelays final) == [500]
        _ -> False

stateScriptedTimeoutWitness :: Bool
stateScriptedTimeoutWitness =
  let root = "/script-state-timeout"
      world = StateTestWorld Map.empty (replicate stateLockMaxAttempts Nothing) Nothing [] [] []
      (result, final) = runScript (acquireStateLockLegs stateTestLegs root Exclusive) world
   in case result of
        Left lockPath ->
          lockPath == busStatePath root <> ".lock"
            && length (stwDelays final) == stateLockMaxAttempts
            && all (== stateLockRetryMicros) (stwDelays final)
            && length (filter (== "busy") (stwOps final)) == stateLockMaxAttempts
        Right _ -> False

kernelPolicy :: RefreshPolicy
kernelPolicy = RefreshPolicy 50_000 400_000 (Just "pre") (Just "post")

kernelSeatPolicy :: RefreshPolicy
kernelSeatPolicy = kernelPolicy {policyTokens = 60_000}

kernelBaseState :: BusState
kernelBaseState = writeRefreshPolicy (Just kernelPolicy) defaultBusState

kernelLocalSeat :: Text -> Int -> BusState
kernelLocalSeat name cursor =
  registerAgent name (Set.singleton (name <> "-topic")) $
    writeRefreshOverride name (Just kernelSeatPolicy) $
      writeTransaction name (fromIntegral (cursor + 100)) $
        writeCursor name (fromIntegral cursor) kernelBaseState

mergeCheckpointWitness :: (Text -> BusState -> BusState -> BusState) -> Bool
mergeCheckpointWitness merge =
  let other =
        ( registerAgent "other" (Set.singleton "other-topic") $
            writeRefreshOverride "other" (Just kernelSeatPolicy) $
              writeTransaction "other" 70 $
                writeCursor "other" 40 kernelBaseState
        )
          { busNames = Set.insert "other" (busNames kernelBaseState),
            busPids = Map.insert "other" 4242 (busPids kernelBaseState),
            busRetirements = Set.insert "other" (busRetirements kernelBaseState)
          }
      local = kernelLocalSeat "seat" 9
      merged = merge "seat" local other
      cleared = merge "seat" (registerAgent "seat" (Set.singleton "seat-topic") kernelBaseState) merged
   in busRefreshDefault merged == Just kernelPolicy
        && busNames merged == Set.union (busNames other) (busNames local)
        && readCursorAll merged "other" == 40
        && readCursorAll merged "seat" == 9
        && Map.lookup "other" (busPids merged) == Just 4242
        && Map.lookup "other" (busAgents merged) == Just (Set.singleton "other-topic")
        && Map.lookup "seat" (busAgents merged) == Just (Set.singleton "seat-topic")
        && Set.member "other" (busRetirements merged)
        && readRefreshPolicy "seat" merged == Just kernelSeatPolicy
        && readCursorAll cleared "seat" == 0
        && readCursorAll cleared "other" == 40
        && readRefreshPolicy "seat" cleared == Just kernelPolicy

mutantMergeClobbers :: Text -> BusState -> BusState -> BusState
mutantMergeClobbers _ local _current = local

rmwTraceWitness :: (BusState -> [(Text, BusState)] -> BusState) -> Bool
rmwTraceWitness run =
  let final = run kernelBaseState [("a", kernelLocalSeat "a" 11), ("b", kernelLocalSeat "b" 22)]
   in readCursorAll final "a" == 11
        && readCursorAll final "b" == 22
        && readTransaction final "a" == Just 111
        && readTransaction final "b" == Just 122

lockedRmwTrace :: BusState -> [(Text, BusState)] -> BusState
lockedRmwTrace = foldl (\current (name, local) -> mergeCheckpoint name local current)

mutantLocklessRmw :: BusState -> [(Text, BusState)] -> BusState
mutantLocklessRmw base = foldl (\_ (name, local) -> mergeCheckpoint name local base) base

stateScriptedUpdateWitness ::
  (StateLegs (Script StateTestWorld) String -> FilePath -> (BusState -> BusState) -> Script StateTestWorld (Either StateKernelError BusState)) ->
  Bool
stateScriptedUpdateWitness update =
  let root = "/script-state-rmw"
      path = busStatePath root
      initialText = encodeBusState kernelBaseState <> "\n"
      world = StateTestWorld (Map.singleton path initialText) [] Nothing [] [] []
      action = do
        first <- update stateTestLegs root (mergeCheckpoint "a" (kernelLocalSeat "a" 11))
        case first of
          Left _ -> pure Nothing
          Right s1 -> do
            second <- update stateTestLegs root (mergeCheckpoint "b" (kernelLocalSeat "b" 22))
            pure $ case second of
              Left _ -> Nothing
              Right s2 -> Just (s1, s2)
      (result, final) = runScript action world
   in case result of
        Just (s1, s2) ->
          readCursorAll s1 "a" == 11
            && readCursorAll s1 "b" == 0
            && readCursorAll s2 "a" == 11
            && readCursorAll s2 "b" == 22
            && readTransaction s2 "a" == Just 111
            && readTransaction s2 "b" == Just 122
            && stwViolations final == []
            && stwLocked final == Nothing
            && decodeBusState (Map.findWithDefault "" path (stwFiles final)) == Right s2
            && length (filter (== "read") (stwOps final)) == 2
            && length (filter (== "write") (stwOps final)) == 2
        Nothing -> False

mutantLocklessUpdate ::
  (Monad m) =>
  StateLegs m h ->
  FilePath ->
  (BusState -> BusState) ->
  m (Either StateKernelError BusState)
mutantLocklessUpdate legs root transition = do
  loaded <- readBusStateWith legs root
  case loaded of
    Left why -> pure (Left (StateUpdateFailed why))
    Right current -> do
      let next = transition current
      writeBusStateWith legs root next
      pure (Right next)

acquireDecisionWitness :: (Text -> CPid -> Maybe Bool -> BusState -> SeatAcquireDecision) -> Bool
acquireDecisionWitness decide =
  let holder = 4242 :: CPid
      self = 99 :: CPid
      state = defaultBusState {busPids = Map.singleton "live" holder}
      installsAs name expected decision = case decision of
        SeatInstall next -> Map.lookup name (busPids next) == Just expected
        SeatBlocked _ -> False
   in decide "live" self (Just True) state == SeatBlocked holder
        && installsAs "live" self (decide "live" self (Just False) state)
        && installsAs "live" self (decide "live" self Nothing state)
        && installsAs "free" self (decide "free" self (Just True) state)
        && installsAs "live" holder (decide "live" holder (Just True) state)

mutantAcquireOverwritesLive :: Text -> CPid -> Maybe Bool -> BusState -> SeatAcquireDecision
mutantAcquireOverwritesLive name self _probe state =
  SeatInstall state {busPids = Map.insert name self (busPids state)}

logLockLifecycleWitness :: Bool
logLockLifecycleWitness =
  let channel = acquireLogLock "lock" logLockClosed :: LogLockChannel String
      (released, closed) = releaseLogLock channel
      (releasedNone, closedNone) = releaseLogLock (logLockClosed :: LogLockChannel String)
   in logLockHandle channel == Just "lock"
        && released == Just "lock"
        && logLockHandle closed == Nothing
        && releasedNone == Nothing
        && logLockHandle closedNone == Nothing

stateLockLifecycleWitness :: Bool
stateLockLifecycleWitness =
  let channel = acquireStateLock "lock" stateLockClosed :: StateLockChannel String
      (released, closed) = releaseStateLock channel
      (releasedNone, closedNone) = releaseStateLock (stateLockClosed :: StateLockChannel String)
   in stateLockHandle channel == Just "lock"
        && released == Just "lock"
        && stateLockHandle closed == Nothing
        && releasedNone == Nothing
        && stateLockHandle closedNone == Nothing

busTopic :: Verbosity -> IO [Bool]
busTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "canonical post and JSONL codec"
  codecChecks <- codecTopic verbosity
  when (verbosity == Axioms) $ putStrLn "incremental JSONL stamper"
  incrementalChecks <- do
    root <- tempRoot "free-agent-incremental-stamper"
    initial <- loadLog root
    (seeded, _) <- commitOne root initial (OPost ["seed"] ["seat"] [] "seed")
    (committed, _) <- commitOne root seeded (OPost ["alice"] ["seat"] [] "one")
    commitCheck <-
      checkV verbosity "explicit commits extend the committed entries and graph index" $
        map (node . snd) (stamperPosts committed) == [0, 1]
          && map (post . snd) (stamperPosts committed) == ["seed", "one"]
    external <- loadLog root
    _ <- commitOne root external (OPost ["external"] ["seat"] [] "external")
    refreshed <- syncLog root committed
    emitCheck <-
      checkV verbosity "sync reconciles an external append into the same committed log" $
        map (node . snd) (stamperPosts refreshed) == [0, 1, 2]
          && map (post . snd) (stamperPosts refreshed) == ["seed", "one", "external"]
    (final, _) <- commitOne root refreshed (OPost ["bob"] ["seat"] [] "two")
    disk <- readLogStrict (root </> "log.jsonl")
    logCheck <-
      checkV verbosity "the in-memory log and complete JSONL log agree" $
        stamperPosts final == disk
    removePathForcibly root
    pure [commitCheck, emitCheck, logCheck]

  streamChecks <- do
    root <- tempRoot "free-agent-commit-stream"
    initial <- loadLog root
    (final, ()) <-
      runK
        (step (commitPosts root))
        (initial, [OPost ["event"] ["seat"] [] (T.pack (show i)) | i <- [1 .. 925 :: Int]])
    disk <- readLogStrict (root </> "log.jsonl")
    streamCheck <-
      checkV verbosity "one loaded log commits a Gateway-sized event stream in order" $
        map (node . snd) (stamperPosts final) == [0 .. 924]
          && stamperPosts final == disk
          && length (readSince final ["seat"] 900) == 25
    removePathForcibly root
    pure [streamCheck]

  when (verbosity == Axioms) $ putStrLn "canonical stamping"
  let seed = Post ["seed"] ["seat"] 0 [] "seed" :: BusPost
      initial = fromCommitted ([("seed", seed)] :: [(T.Text, BusPost)])
      duplicate = fromCommitted ([("first", seed), ("second", seed)] :: [(T.Text, BusPost)]) == Left (DuplicateStamp 0)
      invalid = case initial of
        Right state -> commitStamper "next" (state, OPost ["alice"] ["seat"] [1] "bad") == Left (InvalidCommit 1)
        Left _ -> False
      valid = case initial of
        Right state -> case commitStamper "next" (state, OPost ["alice"] ["seat"] [0] "good") of
          Right (_, stored) -> fst stored == "next" && node (snd stored) == 1
          Left _ -> False
        Left _ -> False
      constantAppend = case initial of
        Right state -> case commitStamper "next" (state {stamperEntries = error "previous entries evaluated"}, OPost ["alice"] ["seat"] [0] "good") of
          Right (next, stored) -> case stamperEntries next of
            latest : _ -> latest == stored
            [] -> False
          Left _ -> False
        Left _ -> False
      boundedRead = case initial of
        Right state -> case commitStamper "next" (state, OPost ["alice"] ["seat"] [0] "good") of
          Right (next, stored) ->
            let bounded = next {stamperEntries = take 2 (stamperEntries next) <> [error "history before the cursor evaluated"]}
             in readSince bounded ["seat"] 1 == [stored]
          Left _ -> False
        Left _ -> False
  stampingChecks <-
    sequence
      [ checkV verbosity "one gateway allocates the next identity and attaches metadata" valid,
        checkV verbosity "forward ancestry is rejected before commitment" invalid,
        checkV verbosity "duplicate committed identities are rejected" duplicate,
        checkV verbosity "commit conses without evaluating previous entries" constantAppend,
        checkV verbosity "cursor reads stop at the first older entry" boundedRead
      ]
  when (verbosity == Axioms) $ putStrLn "bus malformed-row decode"
  decodeChecks <- do
    let line0 = "{\"id\":0,\"ts\":\"2026-11-12T05:00:00\",\"from\":\"a\",\"to\":[\"b\"],\"edge\":[],\"post\":\"hi\"}\n"
        bad = "{\"id\":1,\"ts\":\"2026-08-07T01:01:14.369092+00:00\",\"from\":\"a\",\"to\":[\"b\"],\"edge\":[],\"post\":\"x\"}\n"
    cleanCheck <- checkV verbosity "a clean log decodes as one post" $
      case decodeLogStrict line0 of
        Right [_] -> True
        _ -> False
    malformedCheck <-
      checkV verbosity "a malformed row carries its 1-based row, 0-based offset and parser reason" $
        decodeLogStrict (line0 <> bad)
          == Left (RowError 2 (T.length line0) "ts: expected %Y-%m-%dT%H:%M:%S UTC timestamp")
    blankCheck <- checkV verbosity "blank and whitespace-only lines are tolerated, not flagged" $
      case decodeLogStrict (line0 <> "\n\n   \n" <> line0) of
        Right posts -> length posts == 2
        _ -> False
    pure [cleanCheck, malformedCheck, blankCheck]

  when (verbosity == Axioms) $ putStrLn "same-process bus-handle exclusion"
  handleChecks <- do
    root <- tempRoot "free-agent-handle-exclusion"
    seedLog <- loadLog root
    _ <- commitOne root seedLog (OPost ["seed"] ["seat"] [] "seed")
    started <- newEmptyMVar
    result <- newEmptyMVar
    early <- withBusLock root $ do
      _ <- forkIO $ do
        putMVar started ()
        r <- try @SomeException (loadLog root >>= \state -> commitOne root state (OPost ["writer"] ["seat"] [] "held"))
        putMVar result r
      takeMVar started
      threadDelay 50_000
      timeout 1_000_000 (takeMVar result)
    earlyCheck <- checkV verbosity "a same-process bus writer waits for the file lock" $
      case early of
        Nothing -> True
        Just _ -> False
    settled <- timeout 5_000_000 (takeMVar result)
    errorChecks <- case settled of
      Just (Left err) -> do
        failed <- checkV verbosity "contending writer failed" False
        putStrLn (displayException err)
        pure [failed]
      _ -> pure []
    settledCheck <- checkV verbosity "the contender completes after handle release" $
      case settled of
        Just (Right _) -> True
        _ -> False
    (posts :: [BPost']) <- readLogStrict (root </> "log.jsonl")
    postsCheck <-
      checkV verbosity "both posts survive the excluded handle windows" $
        length posts == 2
    removePathForcibly root
    pure ([earlyCheck] <> errorChecks <> [settledCheck, postsCheck])

  when (verbosity == Axioms) $ putStrLn "locked concurrent file appends"
  lockChecks <- do
    root <- tempRoot "free-agent-lock-stress"
    let writers = 4
        iterations = 25
        total = writers * iterations
    result <- timeout 60_000_000 $ do
      dones <- sequence [newEmptyMVar | _ <- [1 .. writers]]
      mapM_
        ( \(w, done) ->
            forkIO $ do
              writerInitial <- loadLog root
              (_, ids) <-
                foldM
                  ( \(state, ids) i -> do
                      (next, stored) <- commitOne root state (OPost ["w" <> T.pack (show w)] ["seat"] [] (T.pack (show (w, i))))
                      pure (next, node (snd stored) : ids)
                  )
                  (writerInitial, [])
                  [1 .. iterations]
              putMVar done (reverse ids)
        )
        (zip [1 :: Int ..] dones)
      mapM takeMVar dones
    checks <- case result of
      Nothing -> (: []) <$> checkV verbosity "lock stress completes within 60s" False
      Just collected -> do
        idsCheck <-
          checkV verbosity "locked appends return every unique file id exactly once" $
            sort (concat collected) == [0 .. total - 1]
        (posts :: [BPost']) <- readLogStrict (root </> "log.jsonl")
        postsCheck <-
          checkV verbosity "the file contains every locked append exactly once" $
            sort (map (node . snd) posts) == [0 .. total - 1]
        pure [idsCheck, postsCheck]
    removePathForcibly root
    pure checks
  when (verbosity == Axioms) $ putStrLn "bus storage kernel transitions"
  storageChecks <-
    sequence
      [ checkV verbosity "pure commit plan advances the stamper offset by the exact appended row bytes" (logOffsetWitness planLogCommit),
        checkV verbosity "named mutation: append without offset fails the offset witness" (logOffsetWitness planLogCommit && not (logOffsetWitness mutantAppendWithoutOffset)),
        checkV verbosity "log lock retry transitions time out at 10s with capped backoff" (logLockTimeoutWitness logLockDecision),
        checkV verbosity "named mutation: timeout spin ignoring elapsed time fails the log lock retry witness" (logLockTimeoutWitness logLockDecision && not (logLockTimeoutWitness mutantLogTimeoutSpin)),
        checkV verbosity "log lock channel is a visible Nothing -> Just -> Nothing lifecycle" logLockLifecycleWitness,
        checkV verbosity "scripted log lock contention retries, exposes the handle, and releases in order" logScriptedLockWitness,
        checkV verbosity "scripted log lock timeout returns the timeout and does not run the action" logScriptedTimeoutWitness,
        checkV verbosity "scripted log commits share the pure plan, offset, lock legs and JSONL rows" logScriptedCommitWitness,
        checkV verbosity "state lock retry budget decrements from 20k attempts at 500us and times out at zero" (stateLockTimeoutWitness stateLockDecision),
        checkV verbosity "named mutation: state timeout spin ignores the exhausted budget" (stateLockTimeoutWitness stateLockDecision && not (stateLockTimeoutWitness mutantStateTimeoutSpin)),
        checkV verbosity "state lock channel is a visible Nothing -> Just -> Nothing lifecycle" stateLockLifecycleWitness,
        checkV verbosity "scripted state lock contention exposes the handle and releases after the action" stateScriptedLockWitness,
        checkV verbosity "scripted state lock timeout exhausts 20k retries and stops without action" stateScriptedTimeoutWitness,
        checkV verbosity "checkpoint merge preserves other seats, global policy, names and own-row clearing" (mergeCheckpointWitness mergeCheckpoint),
        checkV verbosity "named mutation: merge clobbering other seats fails the checkpoint merge witness" (mergeCheckpointWitness mergeCheckpoint && not (mergeCheckpointWitness mutantMergeClobbers)),
        checkV verbosity "locked sequential RMW preserves both seats' rows and global policy" (rmwTraceWitness lockedRmwTrace),
        checkV verbosity "named mutation: lockless stale-snapshot RMW clobbers the first seat" (rmwTraceWitness lockedRmwTrace && not (rmwTraceWitness mutantLocklessRmw)),
        checkV verbosity "scripted update holds the state lock for read-modify-write and round-trips the snapshot" (stateScriptedUpdateWitness updateBusStateWith),
        checkV verbosity "named mutation: lockless state RMW fails the locked read/write witness" (stateScriptedUpdateWitness updateBusStateWith && not (stateScriptedUpdateWitness mutantLocklessUpdate)),
        checkV verbosity "acquire decision blocks a live recorded PID and installs on dead/absent/self" (acquireDecisionWitness seatAcquireDecision),
        checkV verbosity "named mutation: acquire overwriting a live PID fails the acquisition witness" (acquireDecisionWitness seatAcquireDecision && not (acquireDecisionWitness mutantAcquireOverwritesLive))
      ]
  when (verbosity == Axioms) $ putStrLn "bus storage kernel acquireSeat IO predicate"
  acquireRoot <- tempRoot "free-agent-bus-kernel-acquire"
  _ <- saveBusState acquireRoot (defaultBusState {busPids = Map.singleton "seat" 4242})
  aliveCalls <- newIORef (0 :: Int)
  let aliveTrue pid = modifyIORef' aliveCalls (+ 1) >> pure (pid == 4242)
      aliveFalse _ = modifyIORef' aliveCalls (+ 1) >> pure False
  blockedResult <- acquireSeat acquireRoot defaultBusState "seat" 99 aliveTrue
  callsAfterBlocked <- readIORef aliveCalls
  heldState <- loadBusState acquireRoot
  recoveredResult <- acquireSeat acquireRoot defaultBusState "seat" 99 aliveFalse
  callsAfterRecovered <- readIORef aliveCalls
  let blockedOk = case blockedResult of
        Right (Left pid) -> pid == 4242
        _ -> False
      heldOk = case heldState of
        Right state -> Map.lookup "seat" (busPids state) == Just 4242
        _ -> False
      recoveredOk = case recoveredResult of
        Right (Right state) -> Map.lookup "seat" (busPids state) == Just 99
        _ -> False
  blockedCheck <- checkV verbosity "acquireSeat calls the IO alive predicate on a live PID and leaves it recorded" (blockedOk && callsAfterBlocked == 1 && heldOk)
  recoveredCheck <- checkV verbosity "acquireSeat replaces a dead PID when the IO alive predicate returns False" (recoveredOk && callsAfterRecovered == 2)
  removePathForcibly acquireRoot
  pure (concat [codecChecks, incrementalChecks, streamChecks, stampingChecks, decodeChecks, handleChecks, lockChecks, storageChecks, [blockedCheck, recoveredCheck]])
