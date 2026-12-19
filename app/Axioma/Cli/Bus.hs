{-# LANGUAGE OverloadedStrings #-}

-- | Bus CLI witnesses.
module Axioma.Cli.Bus
  ( cliBusTopic,
  )
where

import Axioma.Test (tempRoot)
import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Circuit.Post (OPost (..), Post (..), closePost, deliversTo)
import Control.Concurrent (forkIO, killThread, newEmptyMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Exception (SomeException, bracket, displayException, try)
import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import FreeAgent.Bus (BPost', OBusPost, Stamper, decodeRow, encodeRow)
import FreeAgent.Bus.Log (commitPost, commitPosts, loadLog, readFileStrict, readLogStrict)
import FreeAgent.Bus.State (BusState (..), defaultBusState, loadBusState, readCursorAll, saveBusState, writeCursor)
import FreeAgent.Cli.Bus (BusCommand (..), Depth (..), SeatCircle (..), Since (..), WatchSpec (..), applyEdgeFlag, busParser, checkEdgeId, runBusCommand, runStatus, seatCircle, threadComponents)
import FreeAgent.Protocol.Heartbeat (Heartbeat (..), readHeartbeat, readRetirement, recordPid, writeRetirement)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info, renderFailure)
import System.Directory (doesFileExist, removePathForcibly)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, hFlush, openFile, stdout, withFile)
import System.Posix.Process (getProcessID)
import System.Process (createProcess, getPid, proc, waitForProcess)
import System.Timeout (timeout)

commitOne :: FilePath -> Stamper UTCTime -> OBusPost -> IO (Stamper UTCTime, BPost')
commitOne root state open = runK (step (commitPost root)) (state, open)

parseTimeText :: Text -> Maybe UTCTime
parseTimeText = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S" . T.unpack

captureStatus :: FilePath -> Depth -> IO Text
captureStatus root depth = do
  hFlush stdout
  bracket (hDuplicate stdout) restore $ \_ -> do
    withFile (root </> "status.out") WriteMode $ \h -> do
      hDuplicateTo h stdout
      runStatus root depth
      hFlush stdout
    readFileStrict (root </> "status.out")
  where
    restore saved = do
      hFlush stdout
      hDuplicateTo saved stdout
      hClose saved

cliBusTopic :: Verbosity -> IO [Bool]
cliBusTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "bus malformed-row CLI refusal"
  decodeChecks <- do
    cliRoot <- tempRoot "free-agent-b12-cli"
    TIO.writeFile (cliRoot </> "log.jsonl") ("{\"id\":0,\"ts\":\"BROKEN\",\"from\":\"a\",\"to\":[\"b\"],\"edge\":[],\"post\":\"x\"}\n")
    refused <- try @SomeException (runBusCommand (ReadCommand cliRoot ["b"] (Just (SinceId 0)) Nothing (Depth 2)))
    cliCheck <- checkV verbosity "a malformed row makes bus read exit non-zero" (isLeft refused)
    removePathForcibly cliRoot
    pure [cliCheck]

  -------------------------------------------------------------------------
  when (verbosity == Axioms) $ putStrLn "bus heartbeat circles"
  heartbeatChecks <- do
    let live = Just (Heartbeat 123 (Just True))
        gone = Just (Heartbeat 123 (Just False))
        unknown = Just (Heartbeat 123 Nothing)
    sequence
      [ checkV verbosity "a live pid is live" $ seatCircle False live == CircleLive,
        checkV verbosity "a dead pid without retirement is crashed" $ seatCircle False gone == CircleCrashed,
        checkV verbosity "an inconclusive pid probe is non-fab" $ seatCircle False unknown == CircleNonFab,
        checkV verbosity "no pid is non-fab" $ seatCircle False Nothing == CircleNonFab,
        checkV verbosity "retirement takes precedence over a live pid" $ seatCircle True live == CircleRetired
      ]

  -------------------------------------------------------------------------
  -- One status snapshot drives census, rows, and raw evidence.
  -------------------------------------------------------------------------
  when (verbosity == Axioms) $ putStrLn "bus unified status"
  statusChecks <- do
    root <- tempRoot "free-agent-unified-status"
    initial <- loadLog root
    _ <-
      runK
        (step (commitPosts root))
        ( initial,
          [ OPost ["retired"] [] [] "retired historical evidence",
            OPost ["participant"] [] [] "participant historical evidence",
            OPost ["alice"] ["busy"] [] "old mail",
            OPost ["alice"] ["busy"] [] "new mail"
          ]
        )
    pid <- getProcessID
    let baseState =
          writeCursor "busy" 3
            . writeCursor "unknown" 0
            . writeRetirement "retired"
            . recordPid "busy" pid
            . recordPid "idle" pid
            $ defaultBusState
    (_, _, _, ph) <- createProcess (proc "sleep" ["0.01"])
    mpid <- getPid ph
    _ <- waitForProcess ph
    pidChecks <- case mpid of
      Nothing -> (: []) <$> checkV verbosity "status oracle acquired a child pid" False
      Just _ -> pure []
    let state = maybe baseState (\deadPid -> recordPid "crashed" deadPid baseState) mpid
    saved <- saveBusState root state
    before <- readFileStrict (root </> "log.jsonl")
    let cursorBefore = readCursorAll state "busy"
    plain <- captureStatus root (Depth 1)
    census <- captureStatus root (Depth 0)
    detailed <- captureStatus root (Depth 2)
    after <- readFileStrict (root </> "log.jsonl")
    loadedAfter <- loadBusState root
    let cursorAfter = readCursorAll state "busy"
    let header = "🟣 2 🔴 1 ⚫ 1 ⚪ 3 | last [#3]"
    snapshotChecks <-
      sequence
        [ checkV verbosity "plain census has exact circles, counts, and last anchor" $
            take 1 (T.lines plain) == [header],
          checkV verbosity "plain rows carry circle, directed unread, and last post" $
            "🟣 busy (1) post [#3]" `elem` T.lines plain,
          checkV verbosity "explicitly retired membership remains visible" $
            "⚫ retired (0) post [#0]" `elem` T.lines plain,
          checkV verbosity "a participant without a pid is non-fab" $
            "⚪ participant (0) post [#1]" `elem` T.lines plain,
          checkV verbosity "a cursor-only name is non-fab" $
            "⚪ unknown (0) no posts" `elem` T.lines plain,
          checkV verbosity "a sender without a pid is non-fab" $
            "⚪ alice (0) post [#3]" `elem` T.lines plain,
          checkV verbosity "status contains the census and all seven members exactly once" $ length (T.lines plain) == 8,
          checkV verbosity "the cursor summary and repeated state prose are gone" $
            not ("cursor summary" `T.isInfixOf` plain)
              && not ("cursor [#" `T.isInfixOf` plain)
              && not ("no heartbeat" `T.isInfixOf` plain)
              && not (" — idle" `T.isInfixOf` plain),
          checkV verbosity "depth zero is exactly the census" $ T.lines census == [header],
          checkV verbosity "depth two retains raw diagnostic evidence" $
            "    cursor: 3" `elem` T.lines detailed
              && "    retired: yes" `elem` T.lines detailed
              && any (\line -> "    pid: " `T.isPrefixOf` line && " live" `T.isSuffixOf` line) (T.lines detailed)
              && any ("    log: " `T.isPrefixOf`) (T.lines detailed)
              && not (any ("    hb: " `T.isPrefixOf`) (T.lines detailed)),
          checkV verbosity "status reads leave the log untouched" $ before == after,
          checkV verbosity "status reloads state without changing it" $
            saved == Right () && loadedAfter == Right state && cursorBefore == cursorAfter
        ]
    let retired = readRetirement state "retired"
    retiredHeartbeat <- readHeartbeat state "retired"
    retiredCheck <-
      checkV verbosity "status leaves independent retirement evidence untouched and invents no pid" $
        retired && retiredHeartbeat == Nothing
    removePathForcibly root
    pure (pidChecks <> snapshotChecks <> [retiredCheck])

  when (verbosity == Axioms) $ putStrLn "bus thread components"
  threadChecks <- do
    let stored i ancestors = case parseTimeText "2026-10-28T00:00:00" of
          Just ts -> (ts, Post ["moka"] [] i ancestors "cycle fixture")
          Nothing -> error "bad thread-cycle fixture timestamp"
        cyclePosts =
          [ stored 1 [2],
            stored 2 [3],
            stored 3 [2],
            stored 7 [],
            stored 8 [7],
            stored 9 [9]
          ]
        unresolvedPosts = [stored 101 [91], stored 113 [91]]
        componentIds posts pid =
          maybe [] (map (node . snd)) $
            listToMaybe [vs | vs <- threadComponents posts, any ((== pid) . node . snd) vs]
        cycleIds = componentIds cyclePosts
    sequence
      [ checkV verbosity "a two-post ancestry cycle keeps its child in one component" (cycleIds 1 == [3, 2, 1]),
        checkV verbosity "ordinary ancestry still resolves to its root" (cycleIds 8 == [8, 7]),
        checkV verbosity "a self-ancestor is its own root" (cycleIds 9 == [9]),
        checkV verbosity "thread grouping accounts for every cyclic and ordinary post" (length (threadComponents cyclePosts) == 3),
        checkV verbosity "a missing parent still forms a stable group" (componentIds unresolvedPosts 101 == [113, 101])
      ]

  when (verbosity == Axioms) $ putStrLn "bus post --edge"
  flagChecks <- do
    root <- tempRoot "free-agent-post-flags"
    initial <- loadLog root
    _ <- commitOne root initial (OPost ["human"] ["seat"] [] "parent")
    let parseFlags = execParserPure defaultPrefs (info (busParser) mempty)
    parseChecks <-
      sequence
        [ checkV verbosity "post --edge reaches the command record" $
            case parseFlags ["post", "--root", root, "--from", "seat", "--post", "reply", "--edge", "0"] of
              Success (PostCommand _ (Just "seat") _ (Just "reply") [0]) -> True
              _ -> False,
          checkV verbosity "post accepts repeated --edge flags" $
            case parseFlags ["post", "--root", root, "--from", "seat", "--post", "reply", "--edge", "0", "--edge", "1"] of
              Success (PostCommand _ _ _ _ [0, 1]) -> True
              _ -> False,
          checkV verbosity "post without --edge stays a root" $
            case parseFlags ["post", "--root", root, "--from", "seat", "--post", "reply"] of
              Success (PostCommand _ _ _ _ []) -> True
              _ -> False,
          checkV verbosity "post rejects the removed --channel flag" $
            case parseFlags ["post", "--root", root, "--from", "seat", "--post", "reply", "--channel", "ops"] of
              Failure _ -> True
              _ -> False,
          checkV verbosity "post rejects the removed --body and --thread flags" $
            case ( parseFlags ["post", "--root", root, "--from", "seat", "--body", "reply"],
                   parseFlags ["post", "--root", root, "--from", "seat", "--post", "reply", "--thread", "0"]
                 ) of
              (Failure _, Failure _) -> True
              _ -> False,
          -- `bus say` was removed: post is the surviving command, and it takes the
          -- piped content say used to take (the parser allows --from with no --post).
          checkV verbosity "bus say is gone from the interface" $
            case parseFlags ["say", "--root", root, "--from", "seat", "--to", "human", "hello"] of
              Failure _ -> True
              _ -> False,
          checkV verbosity "attach and detach are gone from the interface" $
            case (parseFlags ["attach", "--root", root, "person"], parseFlags ["detach", "--root", root, "person"]) of
              (Failure _, Failure _) -> True
              _ -> False,
          checkV verbosity "post accepts --from with no --post, which is the piped-content form" $
            case parseFlags ["post", "--root", root, "--from", "seat", "--to", "human"] of
              Success (PostCommand _ (Just "seat") ["human"] Nothing []) -> True
              _ -> False,
          checkV verbosity "post --help names --post and --edge without the removed flags" $
            case parseFlags ["post", "--help"] of
              Failure f ->
                let msg = T.pack (fst (renderFailure f "free-agent"))
                 in all (`T.isInfixOf` msg) ["--post", "--edge"]
                      && all (not . (`T.isInfixOf` msg)) ["--channel", "--body", "--thread"]
              _ -> False,
          checkV verbosity "status rejects the removed heartbeat-age threshold" $
            case parseFlags ["status", "--threshold", "900"] of
              Failure _ -> True
              _ -> False
        ]
    runBusCommand (PostCommand root (Just "seat") ["ops"] (Just "reply") [0])
    content <- TIO.readFile (root </> "log.jsonl")
    let landed = map snd (mapMaybe (either (const Nothing) Just . decodeRow) (T.lines content))
        replyPost = last landed
    edgeCheck <-
      checkV verbosity "post --edge stores one ancestry edge to the named post" $
        edge replyPost == [0]
    deliveryCheck <-
      checkV verbosity "post delivers to its audience and not to its sender" $
        deliversTo replyPost ["ops"] && not (deliversTo replyPost ["seat"])
    state <- loadBusState root
    namesCheck <-
      checkV verbosity "post registers addresses without inventing agents" $
        case state of
          Left _ -> False
          Right current -> busNames current == Set.fromList ["ops", "seat"] && busAgents current == mempty
    present <- checkEdgeId root 0
    missing <- checkEdgeId root 99
    validationCheck <-
      checkV verbosity "the shared --edge rule accepts an existing id and refuses a typo" $
        present == Right () && case missing of Left _ -> True; Right _ -> False
    let jsonPost = OPost ["a"] ["old"] [] "content" :: OBusPost
        updated = closePost 0 (applyEdgeFlag [4, 5] jsonPost)
    untouchedCheck <-
      checkV verbosity "no edge flag leaves a JSON post untouched" $
        applyEdgeFlag [] jsonPost == jsonPost
    audienceCheck <-
      checkV verbosity "an edge flag sets ancestry without changing the audience" $
        edge updated == [4, 5]
          && to updated == ["old"]
    removePathForcibly root
    pure (parseChecks <> [edgeCheck, deliveryCheck, namesCheck, validationCheck, untouchedCheck, audienceCheck])
  when (verbosity == Axioms) $ putStrLn "glyph payload is text"
  glyphChecks <- do
    root <- tempRoot "free-agent-glyph-text"
    initial <- loadLog root
    _ <- commitOne root initial (OPost ["runner"] ["seat"] [] "🛑")
    stored <- readLogStrict (root </> "log.jsonl")
    glyphCheck <- case map snd stored of
      [p] ->
        checkV verbosity "a bare glyph post is delivered as ordinary text" $
          post p == "🛑" && to p == ["seat"] && deliversTo p ["seat"]
      _ -> checkV verbosity "glyph fixture holds exactly one stored post" False
    removePathForcibly root
    pure [glyphCheck]

  when (verbosity == Axioms) $ putStrLn "bus watch read-only observation"
  watchChecks <- watchWitnesses verbosity

  pure (concat [decodeChecks, heartbeatChecks, statusChecks, threadChecks, flagChecks, glyphChecks, watchChecks])

-- ---------------------------------------------------------------------------
-- watch witnesses
-- ---------------------------------------------------------------------------

decodeWatchLines :: Text -> Maybe [BPost']
decodeWatchLines raw = traverse (either (const Nothing) Just . decodeRow) (T.lines raw)

watchLines :: FilePath -> IO [Text]
watchLines path = do
  exists <- doesFileExist path
  if not exists
    then pure []
    else do
      outcome <- try @SomeException (readFileStrict path)
      pure $ case outcome of
        Right content -> T.lines content
        Left _ -> []

pollWatchLines :: FilePath -> ([Text] -> Bool) -> IO [Text]
pollWatchLines path ready = go (500 :: Int)
  where
    go 0 = watchLines path
    go n = do
      ls <- watchLines path
      if ready ls then pure ls else threadDelay 10_000 >> go (n - 1)

-- | Run a watch command in a background thread with stdout redirected to a
-- scratch file. The follower is cancelled after @during@; the result carries
-- the follower's outcome and the complete captured stdout.
captureWatch :: FilePath -> BusCommand -> IO a -> IO (a, Maybe (Either SomeException ()), Text)
captureWatch scratch cmd during = do
  let outPath = scratch </> "watch.out"
  hFlush stdout
  saved <- hDuplicate stdout
  h <- openFile outPath WriteMode
  hDuplicateTo h stdout
  -- Closing the original handle releases GHC's in-process file lock while the
  -- duplicated stdout descriptor keeps writing to the same file.
  hClose h
  done <- newEmptyMVar
  tid <- forkIO $ do
    outcome <- try @SomeException (runBusCommand cmd)
    _ <- tryPutMVar done outcome
    pure ()
  value <- during
  killThread tid
  outcome <- timeout 3_000_000 (takeMVar done)
  case outcome of
    Just _ -> pure ()
    Nothing -> killThread tid
  hFlush stdout
  hDuplicateTo saved stdout
  hClose saved
  content <- readFileStrict outPath
  pure (value, outcome, content)

watchWitnesses :: Verbosity -> IO [Bool]
watchWitnesses verbosity = do
  parserChecks <- watchParserWitness verbosity
  readOnlyChecks <- watchReadOnlyWitness verbosity
  replayChecks <- watchReplayWitness verbosity
  malformedChecks <- watchMalformedWitness verbosity
  legacyChecks <- watchLegacyWitness verbosity
  pure (parserChecks <> readOnlyChecks <> replayChecks <> malformedChecks <> legacyChecks)

watchParserWitness :: Verbosity -> IO [Bool]
watchParserWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "bus watch CLI parser"
  let parseFlags = execParserPure defaultPrefs (info busParser mempty)
  sequence
    [ checkV verbosity "the read-only filtered watch parses the designed pattern" $
        case parseFlags ["watch", "--root", "scratch", "--read-only", "--from", "deep", "--to", "hermes-tui"] of
          Success (WatchCommand "scratch" (WatchSpec [] ["hermes-tui"] ["deep"] True Nothing)) -> True
          _ -> False,
      checkV verbosity "watch composes positional audience with repeated --to and --from" $
        case parseFlags ["watch", "--root", "scratch", "ops", "--to", "a", "--to", "b", "--from", "x", "--from", "y"] of
          Success (WatchCommand "scratch" (WatchSpec ["ops"] ["a", "b"] ["x", "y"] False Nothing)) -> True
          _ -> False,
      checkV verbosity "watch --since parses a next-post replay cursor" $
        case parseFlags ["watch", "--root", "scratch", "--read-only", "ops", "--since", "4"] of
          Success (WatchCommand "scratch" (WatchSpec ["ops"] [] [] True (Just 4))) -> True
          _ -> False,
      checkV verbosity "watch help separates read-only observation from registration" $
        case parseFlags ["watch", "--help"] of
          Failure f ->
            let msg = T.pack (fst (renderFailure f "free-agent"))
             in all (`T.isInfixOf` msg) ["--read-only", "--from", "--to", "--since", "registers", "writes no state"]
          _ -> False
    ]

watchReadOnlyWitness :: Verbosity -> IO [Bool]
watchReadOnlyWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "bus watch read-only filtered observation"
  root <- tempRoot "free-agent-watch-readonly"
  TIO.writeFile (root </> "log.jsonl") ""
  initial <- loadLog root
  (h1, _) <- commitOne root initial (OPost ["deep"] ["hermes-tui"] [] "old deep match")
  (h2, _) <- commitOne root h1 (OPost ["other"] ["hermes-tui"] [] "old other match")
  let seeded = writeCursor "spectator" 7 defaultBusState
  saved <- saveBusState root seeded
  beforeBytes <- BS.readFile (root </> "state.json")
  let spec = WatchSpec [] ["hermes-tui"] ["deep"] True Nothing
      out = root </> "watch.out"
  (mid, outcome, content) <-
    captureWatch root (WatchCommand root spec) $ do
      threadDelay 400_000
      (n1, _) <- commitOne root h2 (OPost ["deep"] ["hermes-tui"] [] "new deep match")
      afterFirst <- pollWatchLines out (\ls -> length ls >= 1)
      (n2, _) <- commitOne root n1 (OPost ["deep"] ["other"] [] "wrong audience")
      (n3, _) <- commitOne root n2 (OPost ["other"] ["hermes-tui"] [] "wrong author")
      (n4, _) <- commitOne root n3 (OPost ["alice", "bob"] ["hermes-tui"] [] "both wrong")
      threadDelay 300_000
      quiet <- watchLines out
      (n5, _) <- commitOne root n4 (OPost ["deep"] ["hermes-tui"] [] "second deep match")
      _ <- pollWatchLines out (\ls -> length ls >= 2)
      threadDelay 100_000
      finalOut <- watchLines out
      pure (afterFirst, quiet, finalOut, n5)
  afterBytes <- BS.readFile (root </> "state.json")
  afterState <- loadBusState root
  stored <- readLogStrict (root </> "log.jsonl")
  let newMatches = [s | s <- stored, post (snd s) `elem` ["new deep match", "second deep match"]]
      (afterFirst, quiet, finalOut, _) = mid
      bodies ls = map (post . snd) <$> decodeWatchLines (T.unlines ls)
  checks <-
    sequence
      [ checkV verbosity "the filtered watch emits only newly appended deep->hermes-tui posts in committed order" $
          T.lines content == map encodeRow newMatches
            && bodies (T.lines content) == Just ["new deep match", "second deep match"],
        checkV verbosity "history is not replayed at the committed tip" $
          not ("old deep match" `T.isInfixOf` content)
            && not ("old other match" `T.isInfixOf` content),
        checkV verbosity "author and audience mismatches remain silent" $
          bodies afterFirst == Just ["new deep match"]
            && bodies quiet == Just ["new deep match"]
            && bodies finalOut == Just ["new deep match", "second deep match"]
            && all (\needle -> not (needle `T.isInfixOf` content)) ["wrong audience", "wrong author", "both wrong"],
        checkV verbosity "the first selected row is flushed while the watch is still running and cancellation is clean" $
          not (null afterFirst)
            && case outcome of
              Just (Left _) -> True
              _ -> False,
        checkV verbosity "read-only writes identical state.json bytes and performs no registration" $
          saved == Right ()
            && beforeBytes == afterBytes
            && afterState == Right seeded
      ]
  removePathForcibly root
  pure checks

watchReplayWitness :: Verbosity -> IO [Bool]
watchReplayWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "bus watch explicit replay"
  root <- tempRoot "free-agent-watch-replay"
  TIO.writeFile (root </> "log.jsonl") ""
  s0 <- loadLog root
  (s1, _) <- commitOne root s0 (OPost ["deep"] ["hermes-tui"] [] "zero")
  (s2, _) <- commitOne root s1 (OPost ["deep"] ["hermes-tui"] [] "one")
  (s3, _) <- commitOne root s2 (OPost ["deep"] ["hermes-tui"] [] "two")
  (s4, _) <- commitOne root s3 (OPost ["other"] ["hermes-tui"] [] "skip author")
  _ <- commitOne root s4 (OPost ["deep"] ["other"] [] "skip audience")
  let out = root </> "watch.out"
  (_, outcome1, content1) <-
    captureWatch root (WatchCommand root (WatchSpec [] ["hermes-tui"] ["deep"] True (Just 1))) $ do
      _ <- pollWatchLines out (\ls -> length ls >= 2)
      threadDelay 150_000
      pure ()
  stateAfter1 <- doesFileExist (root </> "state.json")
  (_, outcome0, content0) <-
    captureWatch root (WatchCommand root (WatchSpec [] ["hermes-tui"] ["deep"] True (Just 0))) $ do
      _ <- pollWatchLines out (\ls -> length ls >= 3)
      threadDelay 150_000
      pure ()
  stateAfter0 <- doesFileExist (root </> "state.json")
  stored <- readLogStrict (root </> "log.jsonl")
  let bodies raw = map (post . snd) <$> decodeWatchLines raw
      expectedRemaining = [s | s <- stored, node (snd s) >= 1 && node (snd s) <= 2]
  checks <-
    sequence
      [ checkV verbosity "explicit --since replay starts at its next-post cursor and keeps committed order" $
          bodies content1 == Just ["one", "two"]
            && T.lines content1 == map encodeRow expectedRemaining,
        checkV verbosity "--since replay still applies author and audience filters" $
          all (\needle -> not (needle `T.isInfixOf` content1)) ["zero", "skip author", "skip audience"],
        checkV verbosity "--since 0 replays the whole matching history" $
          bodies content0 == Just ["zero", "one", "two"],
        checkV verbosity "read-only replay leaves no state.json behind" $
          not stateAfter1 && not stateAfter0,
        checkV verbosity "replay watch is cancellable and leaves the log untouched" $
          length stored == 5
            && case (outcome1, outcome0) of
              (Just (Left _), Just (Left _)) -> True
              _ -> False
      ]
  removePathForcibly root
  pure checks

watchMalformedWitness :: Verbosity -> IO [Bool]
watchMalformedWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "bus watch malformed log"
  root <- tempRoot "free-agent-watch-malformed"
  TIO.writeFile
    (root </> "log.jsonl")
    "{\"id\":0,\"ts\":\"BROKEN\",\"from\":[\"a\"],\"to\":[\"b\"],\"edge\":[],\"post\":\"x\"}\n"
  let seeded = writeCursor "spectator" 3 defaultBusState
  saved <- saveBusState root seeded
  beforeBytes <- BS.readFile (root </> "state.json")
  let spec = WatchSpec [] ["b"] [] True Nothing
  (_, outcome, content) <-
    captureWatch root (WatchCommand root spec) (threadDelay 200_000)
  afterBytes <- BS.readFile (root </> "state.json")
  check <-
    checkV verbosity "a malformed log makes read-only watch fail loudly without output or state writes" $
      saved == Right ()
        && ( case outcome of
               Just (Left err) -> "malformed JSONL row" `T.isInfixOf` T.pack (displayException err)
               _ -> False
           )
        && T.null (T.strip content)
        && beforeBytes == afterBytes
  removePathForcibly root
  pure [check]

watchLegacyWitness :: Verbosity -> IO [Bool]
watchLegacyWitness verbosity = do
  when (verbosity == Axioms) $ putStrLn "bus watch legacy registration"
  root <- tempRoot "free-agent-watch-legacy"
  TIO.writeFile (root </> "log.jsonl") ""
  let out = root </> "watch.out"
      spec = WatchSpec ["listener"] ["topic"] [] False Nothing
  (_, outcome, content) <-
    captureWatch root (WatchCommand root spec) $ do
      let awaitRegistered 0 = pure ()
          awaitRegistered n = do
            loaded <- loadBusState root
            case loaded of
              Right st
                | Set.fromList ["listener", "topic"] `Set.isSubsetOf` busNames st -> pure ()
              _ -> threadDelay 10_000 >> awaitRegistered (n - 1)
      awaitRegistered (500 :: Int)
      threadDelay 300_000
      current <- loadLog root
      _ <- commitOne root current (OPost ["sender"] ["listener"] [] "legacy note")
      _ <- pollWatchLines out (\ls -> length ls >= 1)
      threadDelay 100_000
      pure ()
  afterState <- loadBusState root
  stored <- readLogStrict (root </> "log.jsonl")
  let registeredNames = case afterState of
        Right st -> Just (busNames st)
        Left _ -> Nothing
  checks <-
    sequence
      [ checkV verbosity "legacy watch registers positional and --to audience names" $
          registeredNames == Just (Set.fromList ["listener", "topic"]),
        checkV verbosity "legacy watch still streams canonical JSONL rows for new posts" $
          decodeWatchLines content == Just stored
            && T.lines content == map encodeRow stored,
        checkV verbosity "legacy follower is cancellable" $
          case outcome of
            Just (Left _) -> True
            _ -> False
      ]
  removePathForcibly root
  pure checks
