{-# LANGUAGE OverloadedStrings #-}

-- | The live seat runtime over one Backend session. Bus bookkeeping moves
-- through an explicit channel; persistence, reports, and fatal-error handling
-- are selected by the caller.
module FreeAgent.Protocol.Runtime
  ( Seat (..),
    AfterTurn (..),
    RebootConfig (..),
    RuntimeConfig (..),
    defaultRuntimeConfig,
    RuntimeEvent (..),
    RuntimeError (..),
    renderRuntimeError,
    runSeat,
    runSeatWith,
    runRefreshedSeat,
    runRefreshedSeatWith,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Circuit.Post (PendingPost, Post (..), pendingPost)
import Circuit.Post.Graph (nextStamp)
import Control.Exception (bracket)
import Control.Monad (foldM, void)
import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import FreeAgent.Agent (Agent, runAgent)
import FreeAgent.Backend
import FreeAgent.Backend.Cli (TranscriptOutcome (..), TranscriptRecord (..), encodeTranscriptLine)
import FreeAgent.Backend.Usage (readHermesUsage)
import FreeAgent.Protocol.Bus (Stamper, commitStamper, initialiseStamper, readFileStrict, readLogStrict, stamperGraph)
import FreeAgent.Protocol.BusFile (Flow (..), tailLog)
import FreeAgent.Protocol.BusState
  ( BusState,
    claimActiveBatch,
    clearActiveBatch,
    defaultBusState,
    readActiveBatch,
    readCursor,
    readCursorAll,
    readCursorMaybe,
    readTransaction,
    recoverCommittedActive,
    recoverTransaction,
    registerAgent,
    writeCursor,
    writeTransaction,
  )
import FreeAgent.Protocol.Heartbeat (clearRetirement, recordPid, writeRetirement)
import FreeAgent.Protocol.Refresh
  ( RefreshConfig (..),
    RefreshObservation (..),
    RefreshPolicy (..),
    RefreshRequest (..),
    RefreshState (..),
    initialRefreshState,
    preserveForRefresh,
    readRefreshPolicy,
    rebootHandoff,
    refresh,
    refreshCadence,
    refreshPolicyPath,
  )
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute)
import System.Environment (setEnv)
import System.FilePath (takeDirectory, (</>))
import System.Posix.Process (getProcessID)
import Text.Read (readMaybe)

maxConsecutiveSkips :: Int
maxConsecutiveSkips = 3

data Seat = Seat
  { seatName :: Text,
    seatNames :: [Text],
    seatRoot :: FilePath,
    seatBackend :: Backend,
    seatPrompt :: Maybe Text -> [(UTCTime, Post Natural [] Text Text)] -> IO Text,
    seatAfterCompleted :: UTCTime -> IO AfterTurn
  }

data AfterTurn
  = CarryOn [PendingPost Natural [] Text Text]
  | StopAfter [PendingPost Natural [] Text Text] RefreshRequest

newtype RebootConfig = RebootConfig
  { rebootSessionFile :: FilePath
  }

data RuntimeConfig = RuntimeConfig
  { runtimeLoad :: IO (Either Text BusState),
    runtimeCheckpoint :: BusState -> IO (Either Text ()),
    runtimeReport :: RuntimeEvent -> IO ()
  }

defaultRuntimeConfig :: RuntimeConfig
defaultRuntimeConfig =
  RuntimeConfig
    { runtimeLoad = pure (Right defaultBusState),
      runtimeCheckpoint = const (pure (Right ())),
      runtimeReport = const (pure ())
    }

data RuntimeEvent = RuntimeInfo Text | RuntimeWarning Text
  deriving (Eq, Show)

data RuntimeError
  = RuntimeLoadError Text
  | RuntimeCheckpointError Text
  | RuntimeBackendStartup BackendOutcome
  | RuntimeBackendUnavailable Text
  | RuntimeBackendFailed Text
  | RuntimeRefreshCadence
  deriving (Eq, Show)

renderRuntimeError :: RuntimeError -> Text
renderRuntimeError = \case
  RuntimeLoadError why -> "bus state load failed: " <> why
  RuntimeCheckpointError why -> "bus state checkpoint failed: " <> why
  RuntimeBackendStartup outcome -> "backend startup failed: " <> T.pack (show outcome)
  RuntimeBackendUnavailable why -> "backend unavailable: " <> why <> "; input left unsettled"
  RuntimeBackendFailed why -> "backend failed: " <> why <> "; input left unsettled"
  RuntimeRefreshCadence -> "refresh supervisor stopped: more than 10 refreshes within 60 seconds"

data BatchFootprint = BatchFootprint
  { footprintPublished :: [Natural],
    footprintTranscript :: [(Natural, Text)],
    footprintActive :: Bool
  }

type RefreshMachine =
  ( Agent (K IO) (RefreshState (Maybe AfterTurn) AfterTurn) (UTCTime, UTCTime) (AfterTurn, RefreshObservation),
    RefreshState (Maybe AfterTurn) AfterTurn
  )

data RuntimeState = RuntimeState
  { runtimeBus :: BusState,
    runtimeStamper :: Stamper,
    runtimeSkips :: Int,
    runtimeRequested :: Maybe RefreshRequest,
    runtimeNote :: Maybe Text,
    runtimeFlow :: Flow,
    runtimeError :: Maybe RuntimeError,
    runtimeHandoff :: Maybe Text,
    runtimeFirstDelivery :: Bool,
    runtimeRefresh :: Maybe (RefreshState (Maybe AfterTurn) AfterTurn)
  }

data SeatResult = SeatResult (Maybe RefreshRequest) (Maybe Text) BusState (Maybe (RefreshState (Maybe AfterTurn) AfterTurn))

runSeat :: Seat -> IO (Either RuntimeError ())
runSeat = runSeatWith defaultRuntimeConfig

runSeatWith :: RuntimeConfig -> Seat -> IO (Either RuntimeError ())
runSeatWith config seat = do
  root <- makeAbsolute (seatRoot seat)
  loaded <- runtimeLoad config
  case loaded of
    Left why -> pure (Left (RuntimeLoadError why))
    Right initial -> void <$> runSeatResult config root seat Nothing initial Nothing

runSeatResult :: RuntimeConfig -> FilePath -> Seat -> Maybe Text -> BusState -> Maybe RefreshMachine -> IO (Either RuntimeError SeatResult)
runSeatResult config root seat handoff initialBus refreshMachine = do
  setEnv "FREE_AGENT_BUS_ROOT" root
  bracket (openBackend (seatBackend seat)) closeSession $ \session ->
    case sessionStartupFailure session of
      Just outcome -> pure (Left (RuntimeBackendStartup outcome))
      Nothing -> run session
  where
    agentName = seatName seat
    names = seatNames seat
    path = root </> "log.jsonl"
    transcript = root </> ".transcripts" </> T.unpack agentName <> ".jsonl"

    run session = do
      pid <- getProcessID
      stamper <- initialiseStamper root
      let recovered =
            recoverCommittedActive agentName $
              maybe initialBus (\recoveredCursor -> writeCursor agentName recoveredCursor initialBus) $
                recoverTransaction (readTransaction initialBus agentName) (readCursorMaybe initialBus agentName)
          cursor = readCursor (nextStamp (stamperGraph stamper)) recovered agentName
          bus =
            clearRetirement agentName
              . recordPid agentName pid
              . writeCursor agentName cursor
              . registerAgent agentName (Set.fromList names)
              $ recovered
          initial =
            RuntimeState
              { runtimeBus = bus,
                runtimeStamper = stamper,
                runtimeSkips = 0,
                runtimeRequested = Nothing,
                runtimeNote = Nothing,
                runtimeFlow = Continue,
                runtimeError = Nothing,
                runtimeHandoff = handoff,
                runtimeFirstDelivery = True,
                runtimeRefresh = fmap snd refreshMachine
              }
      runtimeReport config . RuntimeInfo $
        "🟢 free-agent seat starting: " <> T.intercalate "," names <> " (pid=" <> T.pack (show pid) <> ")"
      runtimeReport config (RuntimeInfo ("   root: " <> T.pack root))
      runtimeReport config (RuntimeInfo ("   cursor: " <> T.pack (show cursor)))
      checked <- checkpoint initial
      case runtimeError checked of
        Just err -> pure (Left err)
        Nothing -> do
          final <- tailLog path names cursor (batchAgent session) checked
          retired <- checkpoint final {runtimeBus = writeRetirement agentName (runtimeBus final)}
          pure $ case runtimeError retired of
            Just err -> Left err
            Nothing -> Right (SeatResult (runtimeRequested retired) (runtimeNote retired) (runtimeBus retired) (runtimeRefresh retired))

    checkpoint state = do
      saved <- runtimeCheckpoint config (runtimeBus state)
      pure $ case (runtimeError state, saved) of
        (Just err, _) -> state {runtimeError = Just err}
        (Nothing, Left why) -> state {runtimeFlow = Halt, runtimeError = Just (RuntimeCheckpointError why)}
        (Nothing, Right ()) -> state

    batchAgent session =
      Channel
        (K (\(state, batch) -> runBatch session state batch >>= checkpoint))
        (K (\state -> pure (state, runtimeFlow state)))

    appendPost pending state = do
      (newStamper, stored) <- commitStamper root (runtimeStamper state, pending)
      pure (state {runtimeStamper = newStamper}, stored)

    publish posts state = foldM (\current pending -> fst <$> appendPost pending current) state posts

    runBatch _ state [] = pure state {runtimeFlow = Continue}
    runBatch backendSession state (stored : rest) = do
      let ordinary = stored : rest
          deliverable = filter (notElem agentName . from . snd) ordinary
          batchCursor = stamp (snd (last ordinary)) + 1
          current = readCursorAll (runtimeBus state) agentName
          nextCursor = max current batchCursor
      if null deliverable
        then pure state {runtimeBus = writeCursor agentName nextCursor (runtimeBus state), runtimeFlow = Continue}
        else deliverBatch backendSession state deliverable nextCursor

    deliverBatch backendSession state storedBatch nextCursor = do
      prior <- readBatchFootprint root (runtimeBus state) agentName batchIds
      if footprintAmbiguous prior
        then ambiguousBatch state
        else attempt state 1 AutomaticSession
      where
        batchIds = map (stamp . snd) storedBatch
        senders = nub [sender | p <- map snd storedBatch, sender <- from p, sender /= agentName]
        ids = T.intercalate "," (map (T.pack . show) batchIds)
        senderNote
          | null senders = ""
          | otherwise = "; sender " <> T.intercalate "," senders

        notice line current = do
          footprint <- readBatchFootprint root (runtimeBus current) agentName batchIds
          (next, _) <-
            appendPost
              ( pendingPost [agentName] [] $
                  line
                    <> senderNote
                    <> "; "
                    <> renderFootprint footprint
                    <> "; unaddressed on purpose — answering this would spend a turn on it"
              )
              current
          pure next

        ambiguousBatch current = do
          runtimeReport config . RuntimeWarning $ "🟡 " <> agentName <> " ambiguous recovery on posts " <> ids <> "; client not re-invoked"
          next <-
            notice
              "🔴 ambiguous recovery on posts; prior output or turn evidence exists, so automatic replay is refused; reconcile the batch explicitly"
              current
          pure next {runtimeFlow = Halt}

        completedAfter current ended = case (refreshMachine, runtimeRefresh current) of
          (Just (machine, _), Just machineState) -> do
            (next, (after, observation)) <- runAgent machine (machineState, (ended, ended))
            after' <- case observation of
              RefreshDisabled -> pure after
              RefreshPolicyUnavailable err -> do
                runtimeReport config (RuntimeWarning ("refresh policy unavailable: " <> err))
                pure after
              RefreshUsageUnavailable err -> do
                runtimeReport config (RuntimeWarning ("refresh usage unavailable: " <> err))
                pure after
              RefreshObserved _ -> pure after
              RefreshRequested request -> do
                let refreshNotice =
                      pendingPost [agentName] [] $
                        "🔵 automatic refresh at " <> T.pack (show (requestTokens request)) <> " prompt tokens"
                pure $ case after of
                  CarryOn posts -> StopAfter (posts <> [refreshNotice]) request
                  StopAfter {} -> after
            pure (after', Just next)
          _ -> do
            after <- seatAfterCompleted seat ended
            pure (after, Nothing)

        attempt current n sessionChoice = do
          prompt <-
            seatPrompt
              seat
              (if runtimeFirstDelivery current then runtimeHandoff current else Nothing)
              storedBatch
          started <- getCurrentTime
          let (claimed, claimedBus) = claimActiveBatch agentName batchIds (runtimeBus current)
              claimedState = current {runtimeBus = claimedBus, runtimeFirstDelivery = False}
          if not claimed
            then ambiguousBatch current
            else do
              accepted <- sendSession backendSession (BackendRequest prompt sessionChoice)
              case accepted of
                Left err -> environmentFailed (clearActive claimedState) ("send refused: " <> T.pack (show err))
                Right () -> drain claimedState n sessionChoice started

        drain current n sessionChoice started = do
          event <- nextEvent backendSession
          case event of
            Output output -> do
              (next, _) <- appendPost (pendingPost [agentName] [] (outputText output)) current
              drain next n sessionChoice started
            Settled (Unavailable why) -> environmentFailed (clearActive current) why
            Settled outcome -> do
              ended <- getCurrentTime
              recordTranscript n outcome started ended
              let cleared = case outcome of
                    Ceiling {} -> current
                    Exhausted {} -> current
                    _ -> clearActive current
              case outcome of
                Completed _ -> do
                  (after, nextRefresh) <- completedAfter current ended
                  let (extra, stopRequest, verdict) = case after of
                        CarryOn posts -> (posts, Nothing, Continue)
                        StopAfter posts request -> (posts, Just request, Halt)
                      settled =
                        cleared
                          { runtimeBus = writeCursor agentName nextCursor . writeTransaction agentName nextCursor $ runtimeBus cleared,
                            runtimeSkips = 0,
                            runtimeRequested = stopRequest,
                            runtimeFlow = verdict,
                            runtimeRefresh = nextRefresh
                          }
                  published <- publish extra settled
                  case stopRequest >>= policyPreReboot . requestPolicy of
                    Nothing -> pure published
                    Just prompt -> do
                      (next, note) <- leaveNote published prompt
                      pure next {runtimeNote = note}
                Cancelled _ -> pure cleared {runtimeFlow = Halt}
                Stale why _
                  | sessionChoice == AutomaticSession -> do
                      runtimeReport config . RuntimeWarning $
                        "🟡 " <> agentName <> " stale session on posts " <> ids <> "; one explicit fresh attempt: " <> T.take 200 why
                      attempt cleared (n + 1) FreshSession
                  | otherwise -> failedBatch cleared ("stale fresh session: " <> why)
                Failed kind why _ -> failedBatch cleared (outcomeDetail kind why)
                Ceiling why _ -> terminalBatch cleared "tool-iteration ceiling" why
                Exhausted why _ -> terminalBatch cleared "context exhaustion" why
                Interrupted why _ -> interruptedBatch cleared why

        clearActive current = current {runtimeBus = clearActiveBatch agentName (runtimeBus current)}

        recordTranscript n outcome started ended =
          appendBackendTranscript transcript (stamp (snd (last storedBatch))) started ended (Just n) outcome

        leaveNote current prompt = do
          started <- getCurrentTime
          accepted <- sendSession backendSession (BackendRequest prompt AutomaticSession)
          case accepted of
            Left err -> do
              runtimeReport config . RuntimeWarning . T.pack $
                "pre-reboot prompt refused: " <> show err <> "; restarting without a note"
              pure (current, Nothing)
            Right () -> drainNote current started []
          where
            drainNote noteState started chunks = do
              event <- nextEvent backendSession
              case event of
                Output output -> do
                  (next, _) <- appendPost (pendingPost [agentName] [] (outputText output)) noteState
                  let chunks' = case outputChannel output of
                        ReplyOutput -> outputText output : chunks
                        _ -> chunks
                  drainNote next started chunks'
                Settled outcome -> do
                  ended <- getCurrentTime
                  recordTranscript 1 outcome started ended
                  case outcome of
                    Completed _ -> pure (noteState, Just (T.intercalate "\n" (reverse chunks)))
                    _ -> do
                      runtimeReport config . RuntimeWarning . T.pack $
                        "pre-reboot prompt did not complete: " <> take 200 (show outcome) <> "; restarting without a note"
                      pure (noteState, Nothing)

        environmentFailed current why = do
          next <- notice ("🔴 backend unavailable on posts " <> ids <> "; no turn started and the cursor is unmoved") current
          pure next {runtimeFlow = Halt, runtimeError = Just (RuntimeBackendUnavailable why)}

        failedBatch current why = do
          next <- notice ("🔴 backend failed on posts " <> ids <> "; no automatic retry or skip; reconcile before restart") current
          pure next {runtimeFlow = Halt, runtimeError = Just (RuntimeBackendFailed why)}

        interruptedBatch current why = do
          runtimeReport config . RuntimeWarning $
            "🔴 " <> agentName <> " interrupted on posts " <> ids <> "; input left unsettled: " <> T.take 400 why
          next <- notice ("🔴 interrupted on posts " <> ids <> "; no automatic replay and the cursor is unmoved") current
          pure next {runtimeFlow = Halt}

        terminalBatch current kind why = do
          runtimeReport config . RuntimeWarning $
            "🔴 " <> agentName <> " " <> kind <> " on posts " <> ids <> "; committed without replay: " <> T.take 400 why
          next <- notice ("🔴 " <> kind <> " on posts " <> ids <> "; batch closed as a terminal decision without replay") current
          let seen = runtimeSkips next + 1
          pure
            next
              { runtimeBus = clearActiveBatch agentName . writeCursor agentName nextCursor . writeTransaction agentName nextCursor $ runtimeBus next,
                runtimeSkips = seen,
                runtimeFlow = if seen >= maxConsecutiveSkips then Halt else Continue
              }

runRefreshedSeat :: RebootConfig -> Seat -> IO (Either RuntimeError ())
runRefreshedSeat = runRefreshedSeatWith defaultRuntimeConfig

runRefreshedSeatWith :: RuntimeConfig -> RebootConfig -> Seat -> IO (Either RuntimeError ())
runRefreshedSeatWith config rebootConfig seat = do
  root <- makeAbsolute (seatRoot seat)
  loaded <- runtimeLoad config
  case loaded of
    Left why -> pure (Left (RuntimeLoadError why))
    Right initial -> supervise root initial Nothing (initialRefreshState Nothing)
  where
    agentConfig =
      RefreshConfig
        (readRefreshPolicy (refreshPolicyPath (seatRoot seat)) (seatName seat))
        (fmap snd <$> readHermesUsage (rebootSessionFile rebootConfig))
    mainAgent :: Agent (K IO) (Maybe AfterTurn) UTCTime AfterTurn
    mainAgent =
      Channel
        (K (\(_, at) -> Just <$> seatAfterCompleted seat at))
        ( K $ \case
            Just after -> pure (Nothing, after)
            Nothing -> error "FreeAgent.Protocol.Runtime.mainAgent: emit before commit"
        )
    refreshAgent = refresh agentConfig mainAgent

    supervise root bus handoff initial = do
      result <- runSeatResult config root seat handoff bus (Just (refreshAgent, initial))
      case result of
        Left err -> pure (Left err)
        Right (SeatResult Nothing _ _ _) -> pure (Right ())
        Right (SeatResult (Just request) note nextBus nextState) -> do
          let next = fromMaybe initial nextState
              (current, limited) = refreshCadence (requestedAt request) (refreshHistory next)
          if limited
            then pure (Left RuntimeRefreshCadence)
            else do
              archive <- preserveForRefresh nextBus (seatName seat) (rebootSessionFile rebootConfig) request
              supervise
                root
                nextBus
                (rebootHandoff (policyPostReboot (requestPolicy request)) note archive)
                next {refreshHistory = current, refreshPending = Nothing}

appendBackendTranscript :: FilePath -> Natural -> UTCTime -> UTCTime -> Maybe Int -> BackendOutcome -> IO ()
appendBackendTranscript path postId started ended attempt outcome = do
  createDirectoryIfMissing True (takeDirectory path)
  TIO.appendFile path (encodeTranscriptLine record <> "\n")
  where
    evidence = case outcome of
      Completed value -> Just value
      Cancelled value -> Just value
      Failed _ _ value -> Just value
      Stale _ value -> Just value
      Exhausted _ value -> Just value
      Interrupted _ value -> Just value
      Ceiling _ value -> Just value
      Unavailable _ -> Nothing
    transcriptOutcome = case outcome of
      Completed _ -> TranscriptSettled
      Cancelled _ -> TranscriptCancelled
      Interrupted _ _ -> TranscriptCancelled
      _ -> TranscriptFailed
    fallbackExit = case outcome of
      Completed _ -> 0
      Cancelled _ -> 130
      Interrupted _ _ -> 130
      _ -> 1
    record =
      TranscriptRecord
        { trStamp = fromIntegral postId,
          trTimestamp = started,
          trExitCode = fromMaybe fallbackExit (evidence >>= evidenceExitCode),
          trElapsedMs = floor (realToFrac (diffUTCTime ended started) * (1000 :: Double)),
          trOutcome = transcriptOutcome,
          trAttempt = attempt,
          trSessionId = evidence >>= evidenceSessionId,
          trRaw = T.intercalate "\n" (filter (not . T.null) [maybe "" evidenceRawOutput evidence, fromMaybe "" (evidence >>= evidenceUsage)])
        }

outcomeDetail :: FailureKind -> Text -> Text
outcomeDetail kind why = T.pack (show kind) <> ": " <> why

footprintAmbiguous :: BatchFootprint -> Bool
footprintAmbiguous footprint =
  footprintActive footprint || any ((== "settled") . snd) (footprintTranscript footprint)

renderFootprint :: BatchFootprint -> Text
renderFootprint footprint =
  "evidence published " <> published <> "; transcript " <> rows <> "; active " <> if footprintActive footprint then "yes" else "no"
  where
    published = case footprintPublished footprint of
      [] -> "none"
      ids -> T.intercalate "," (map (T.pack . show) ids)
    rows = case footprintTranscript footprint of
      [] -> "none"
      values ->
        T.pack (show (length values))
          <> " rows ("
          <> T.intercalate "," [T.pack (show pid) <> ":" <> outcome | (pid, outcome) <- values]
          <> ")"

readBatchFootprint :: FilePath -> BusState -> Text -> [Natural] -> IO BatchFootprint
readBatchFootprint root bus agentName ids = do
  published <- readPublished
  transcript <- readTranscript
  let active = maybe False (any (`elem` ids)) (readActiveBatch bus agentName)
  pure (BatchFootprint published transcript active)
  where
    readPublished = do
      let path = root </> "log.jsonl"
      exists <- doesFileExist path
      if not exists
        then pure []
        else do
          posts <- readLogStrict path
          pure
            [ stamp (snd stored)
            | stored <- posts,
              let post = snd stored,
              agentName `elem` from post,
              any (`elem` ids) (edge post)
            ]
    readTranscript = do
      let path = root </> ".transcripts" </> T.unpack agentName <> ".jsonl"
      exists <- doesFileExist path
      if not exists
        then pure []
        else do
          content <- readFileStrict path
          pure
            [ (pid, outcome)
            | line <- T.lines content,
              Just pid <- [rowPost line],
              pid `elem` ids,
              Just outcome <- [rowOutcome line]
            ]
    rowPost line = readMaybe . T.unpack . T.takeWhile (/= ',') =<< T.stripPrefix "{\"post_id\":" line
    rowOutcome line = case T.breakOn "\"outcome\":\"" line of
      (_, rest)
        | T.null rest -> Nothing
        | otherwise -> Just (T.takeWhile (/= '"') (T.drop (T.length "\"outcome\":\"") rest))
