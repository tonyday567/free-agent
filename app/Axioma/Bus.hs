{-# LANGUAGE OverloadedStrings #-}

-- | File-log, CLI, and runtime witnesses.
module Axioma.Bus
  ( busTopic,
  )
where

import Axioma.Common (assert, mkPost, tempRoot, testPost)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..))
import Circuit.Parser.Framing (RowError (..), TimedPost, decodeRow)
import Circuit.Post (Addressed (..), Post, PostF (..), Stamp, Stamped (..), deliversTo)
import Circuit.Post.Graph (nextStamp, toStamped)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, bracket, evaluate, try)
import Control.Monad (replicateM)
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, getCurrentTime, parseTimeM)
import Data.Time.Format.ISO8601 (iso8601Show)
import Free.Agent.Agent (Pending, PureAgent, cellToAgent, loop, tape)
import Free.Agent.Agent.Runner (runAgentLoop)
import Free.Agent.Bus (decodeLogStrict, initialiseStamper, postLocal, readFileStrict, readLogStrict, stamperBody, stamperGraph)
import Free.Agent.Bus.Claim (claimTask, listClaims)
import Free.Agent.Bus.Cli (BusCommand (..), Depth (..), SeatCircle (..), Since (..), applyThreadFlag, busParser, checkThreadId, readyPosts, readyWarnings, runBusCommand, runStatus, seatCircle)
import Free.Agent.Bus.File (QuiesceConfig (..), readCursor, readTransaction, writeCursor, writeTransaction)
import Free.Agent.Bus.Heartbeat (HbState (..), hbPath, parseHb, readHeartbeat, writeHeartbeat)
import Free.Agent.Delivery (Invocation (..), Turn, TurnResult (..), deliverTo, newDeliveryGrant, replyAct)
import Free.Agent.Mark (Mark (..), controlMark, isHalt, markGlyph)
import Free.Agent.Protocol (Protocol (..), defaultProtocol)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info, renderFailure)
import System.Directory (doesFileExist, removePathForcibly)
import System.Environment (getExecutablePath, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (WriteMode), hClose, hFlush, hGetLine, stdout, withFile)
import System.Posix.Process (getProcessID)
import System.Process (CreateProcess (..), StdStream (CreatePipe), createProcess, getPid, proc, readProcessWithExitCode, terminateProcess, waitForProcess)
import System.Timeout (timeout)

parseTimeText :: Text -> Maybe UTCTime
parseTimeText = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S" . T.unpack

ioTurn :: IO [Pending Text Text] -> IO (Turn [Pending Text Text])
ioTurn action =
  deliverTo
    (\_ _ -> pure Invocation {runInvocation = TurnResponse <$> action, cancelInvocation = pure False})
    ()
    ""

runTestAgent :: Text -> [Text] -> FilePath -> Maybe QuiesceConfig -> ([TimedPost] -> IO (Turn [Pending Text Text])) -> IO ()
runTestAgent agentName names root mQuiesce handle = do
  grant <- newDeliveryGrant 100
  runAgentLoop agentName names root mQuiesce grant handle

captureStatus :: FilePath -> Depth -> IO Text
captureStatus root depth = do
  hFlush stdout
  bracket (hDuplicate stdout) restore $ \_ -> do
    withFile (root </> "status.out") WriteMode $ \h -> do
      hDuplicateTo h stdout
      runStatus root 0 depth
      hFlush stdout
    readFileStrict (root </> "status.out")
  where
    restore saved = do
      hFlush stdout
      hDuplicateTo saved stdout
      hClose saved

-- | The free-agent binary built beside this oracle — the code under test,
-- never the installed copy, which predates the changes this oracle pins.
seatBinary :: IO FilePath
seatBinary = do
  myPath <- takeDirectory <$> getExecutablePath
  pure (myPath </> ".." </> ".." </> ".." </> "free-agent" </> "build" </> "free-agent" </> "free-agent")

busTopic :: IO ()
busTopic = do
  putStrLn "incremental JSONL stamper"
  do
    root <- tempRoot "free-agent-incremental-stamper"
    _ <- postLocal root (mkPost "seed" ["seat"] "seed")
    initial <- initialiseStamper root
    let machine = stamperBody root
    committed <- runK (commit machine) (initial, mkPost "alice" ["seat"] "one")
    (observed, graph) <- runK (emit machine) committed
    assert "incremental commits extend an initialised graph" $
      nextStamp (stamperGraph observed) == 2
        && map (post . stamped . stamped) (toStamped graph) == ["seed", "one"]
    _ <- postLocal root (mkPost "external" ["seat"] "external")
    (refreshed, externalGraph) <- runK (emit machine) observed
    assert "emit independently reconciles an external append" $
      nextStamp (stamperGraph refreshed) == 3
        && map (post . stamped . stamped) (toStamped externalGraph) == ["seed", "one", "external"]
    final <- runK (commit machine) (refreshed, mkPost "bob" ["seat"] "two")
    disk <- readLogStrict (root </> "log.jsonl")
    assert "the incremental graph and complete JSONL log agree" $
      nextStamp (stamperGraph final) == 4 && toStamped (stamperGraph final) == disk
    removePathForcibly root

  -------------------------------------------------------------------------
  -- Decode failures: a malformed row is named, not silently dropped (B12).
  -------------------------------------------------------------------------
  putStrLn "bus malformed-row decode"
  do
    let line0 = "{\"id\":0,\"ts\":\"2026-11-12T05:00:00\",\"from\":\"a\",\"to\":[\"b\"],\"thread\":[],\"body\":\"hi\"}\n"
        bad = "{\"id\":1,\"ts\":\"2026-08-07T01:01:14.369092+00:00\",\"from\":\"a\",\"to\":[\"b\"],\"thread\":[],\"body\":\"x\"}\n"
    assert "a clean log decodes as one post" $
      case decodeLogStrict line0 of
        Right [_] -> True
        _ -> False
    assert "a malformed row carries its 1-based row, 0-based offset and parser reason" $
      decodeLogStrict (line0 <> bad)
        == Left (RowError 2 (T.length line0) "ts: expected %Y-%m-%dT%H:%M:%S UTC timestamp")
    assert "blank and whitespace-only lines are tolerated, not flagged" $
      case decodeLogStrict (line0 <> "\n\n   \n" <> line0) of
        Right posts -> length posts == 2
        _ -> False
    -- The CLI refuses loudly: a malformed row exits non-zero rather than
    -- masquerading as an empty inbox (the B12 failure the probe showed).
    cliRoot <- tempRoot "free-agent-b12-cli"
    TIO.writeFile (cliRoot </> "log.jsonl") ("{\"id\":0,\"ts\":\"BROKEN\",\"from\":\"a\",\"to\":[\"b\"],\"thread\":[],\"body\":\"x\"}\n")
    refused <- try @SomeException (runBusCommand defaultProtocol (ReadCommand cliRoot ["b"] (Just (SinceId 0)) Nothing (Depth 2)))
    assert "a malformed row makes bus read exit non-zero" (isLeft refused)
    removePathForcibly cliRoot

  -------------------------------------------------------------------------
  -- Claims: exclusive creation has one winner; foreign markers do not make
  -- the listing partial (B25/B26).
  -------------------------------------------------------------------------
  putStrLn "bus claim atomics and malformed markers"
  do
    root <- tempRoot "free-agent-claims"
    completions <- replicateM 32 newEmptyMVar
    mapM_
      (\(n, done) -> forkIO (claimTask root 7 ("seat-" <> T.pack (show n)) >>= putMVar done))
      (zip [1 :: Int ..] completions)
    winners <- mapM takeMVar completions
    assert "B25 concurrent claimants produce exactly one winner" $
      length (filter id winners) == 1
    TIO.writeFile (root </> ".claim-foreign") "other"
    claims <- listClaims root
    assert "B26 a foreign marker is skipped while the valid claim remains visible" $
      case claims of
        [(n, holder)] -> n == 7 && not (T.null holder)
        _ -> False
    removePathForcibly root

  -------------------------------------------------------------------------
  -- Launch-root authority (B11/B13): a seat's delivery and publication must
  -- share one root — the launch root. A turn that posts through a rootless
  -- `bus post` subprocess (the model's tool-call path) must land on the
  -- launch root, never a stale alternate root the child's cwd happens to sit
  -- on. runSeat pins FREE_AGENT_BUS_ROOT to the absolute launch root; this
  -- oracle launches a real cmd-backend seat whose turn posts a DONE rootlessly
  -- from a stale cwd and asserts it lands on the delivery root. Reverting the
  -- pin makes the DONE escape to the stale root and this oracle goes red.
  -------------------------------------------------------------------------
  putStrLn "bus launch-root authority"
  do
    launch <- tempRoot "free-agent-b11-launch"
    stale <- tempRoot "free-agent-b11-stale"
    _ <- postLocal launch (mkPost "free" ["seat"] "TASK publish a DONE")
    _ <- postLocal stale (mkPost "bootstrap" [] "stale bus")
    writeCursor launch "seat" 0
    _ <- postLocal launch (mkPost "free" ["seat"] (markGlyph Landed))
    seatBin <- seatBinary
    -- /bin/sh swallows the appended body as $0; the turn posts a DONE with no
    -- --root, so the seat's pinned root (not the cwd) decides the bus.
    let script = seatBin <> " bus post --from seat --to runner --body DONE-b11-witness >/dev/null"
        cmd =
          ( proc
              seatBin
              ["cmd", "--root", launch, "--name", "seat", "--cmd", "/bin/sh", "--quiesce", "2", "--pitboss", "free", "--", "-c", script]
          )
            { cwd = Just stale
            }
    (_, _, _, ph) <- createProcess cmd
    exited <- timeout 30_000_000 (waitForProcess ph)
    case exited of
      Nothing -> terminateProcess ph
      Just _ -> pure ()
    launchLog <- readFileStrict (launch </> "log.jsonl")
    staleLog <- readFileStrict (stale </> "log.jsonl")
    assert "the seat exited cleanly" (exited == Just ExitSuccess)
    assert "the DONE landed on the launch root" ("DONE-b11-witness" `T.isInfixOf` launchLog)
    assert "the stale root did not receive the DONE" (not ("DONE-b11-witness" `T.isInfixOf` staleLog))
    removePathForcibly launch
    removePathForcibly stale

  -------------------------------------------------------------------------
  -- CLI poll and post keep the named bus root separate from arbitrary paths
  -- named in prompts and replies.
  -------------------------------------------------------------------------
  putStrLn "bus post anti-pollution"
  do
    busRoot <- tempRoot "free-agent-post-root"
    badRoot <- tempRoot "free-agent-post-other"
    freeAgentBin <- seatBinary
    _ <- postLocal busRoot (mkPost "seed" ["agent"] "seed")
    unsetEnv "FREE_AGENT_BUS_ROOT"
    (code, _, err) <-
      readProcessWithExitCode
        freeAgentBin
        [ "bus",
          "post",
          "--root",
          busRoot,
          "--from",
          "tester",
          "--to",
          "agent",
          "--thread",
          "0",
          "--body",
          badRoot
        ]
        ""
    assert "bus post exits successfully" (code == ExitSuccess)
    assert "bus post reports no shell errors" (null err)
    own <- TIO.readFile (busRoot </> "log.jsonl")
    assert "bus post writes the named root" (T.pack badRoot `T.isInfixOf` own)
    otherExists <- doesFileExist (badRoot </> "log.jsonl")
    assert "bus post does not write a body-named path" (not otherExists)
    removePathForcibly busRoot
    removePathForcibly badRoot

  putStrLn "bus watch flushes addressed rows to a pipe"
  do
    root <- tempRoot "free-agent-watch-pipe"
    TIO.writeFile (root </> "log.jsonl") ""
    freeAgentBin <- seatBinary
    (_, Just pipe, _, handle) <-
      createProcess
        (proc freeAgentBin ["bus", "watch", "--root", root, "repl"])
          { std_out = CreatePipe
          }
    threadDelay 200_000
    _ <- postLocal root (mkPost "alice" ["repl"] "watched")
    line <- timeout 5_000_000 (hGetLine pipe)
    terminateProcess handle
    _ <- waitForProcess handle
    hClose pipe
    assert "watch emits and flushes an addressed post to its pipe" $
      case line of
        Just row -> "watched" `T.isInfixOf` T.pack row
        Nothing -> False
    removePathForcibly root

  -------------------------------------------------------------------------
  -- Heartbeat evidence maps to the six status circles.
  -------------------------------------------------------------------------
  putStrLn "bus heartbeat circles"
  do
    root <- tempRoot "free-agent-heartbeat"
    now <- getCurrentTime
    pid <- getProcessID
    let old = addUTCTime (-3600) now
        older = addUTCTime (-7200) now
        brief = addUTCTime (-1200) now
    writeHeartbeat root "live" Idle
    current <- readHeartbeat root "live"
    assert "heartbeat writer records the seat pid" $
      case current of
        Just (Idle, _, Just writtenPid) -> writtenPid == pid
        _ -> False
    assert "legacy heartbeat files still parse without a pid" $
      case parseHb "idle 2026-10-28T00:00:00Z" of
        Just (Idle, _, Nothing) -> True
        _ -> False
    idleCircle <- seatCircle 900 now (Just (Idle, brief, Just pid))
    assert "a live idle seat under the hour is ready" $ idleCircle == CircleReady
    parkedCircle <- seatCircle 900 now (Just (Idle, older, Just pid))
    assert "a live idle seat past the hour is parked" $ parkedCircle == CircleParked
    legacyCircle <- seatCircle 900 now (Just (Idle, old, Nothing))
    assert "an unverifiable stale legacy heartbeat is non-fab" $ legacyCircle == CircleNonFab
    wakeCircle <- seatCircle 900 now (Just (Wake, now, Just pid))
    assert "a starting seat is ready" $ wakeCircle == CircleReady
    workingCircle <- seatCircle 900 now (Just (Working, old, Just pid))
    assert "long work with a live pid is still working" $ workingCircle == CircleWorking
    legacyWorkingCircle <- seatCircle 900 now (Just (Working, old, Nothing))
    assert "stale legacy work has no fab liveness claim" $ legacyWorkingCircle == CircleNonFab
    freshCircle <- seatCircle 900 now (Just (Working, now, Just pid))
    assert "fresh work is working" $ freshCircle == CircleWorking
    absentCircle <- seatCircle 900 now Nothing
    assert "no heartbeat is non-fab" $ absentCircle == CircleNonFab
    (_, _, _, ph) <- createProcess (proc "sleep" ["0.01"])
    mpid <- getPid ph
    _ <- waitForProcess ph
    case mpid of
      Nothing -> assert "dead-pid oracle acquired a child pid" False
      Just deadPid -> do
        deadCircle <- seatCircle 900 now (Just (Working, old, Just deadPid))
        assert "a dead pid without explicit retirement is crashed" $ deadCircle == CircleCrashed
    retiredCircle <- seatCircle 900 now (Just (Dead, old, Just pid))
    assert "an explicit dead marker is retired" $ retiredCircle == CircleRetired
    removePathForcibly root

  -------------------------------------------------------------------------
  -- One status snapshot drives census, rows, and raw evidence.
  -------------------------------------------------------------------------
  putStrLn "bus unified status"
  do
    root <- tempRoot "free-agent-unified-status"
    _ <- postLocal root (mkPost "retired" [] "retired historical evidence")
    _ <- postLocal root (mkPost "participant" [] "participant historical evidence")
    _ <- postLocal root (mkPost "alice" ["busy"] "old mail")
    _ <- postLocal root (mkPost "alice" ["busy"] "new mail")
    writeHeartbeat root "idle" Idle
    writeHeartbeat root "busy" Working
    writeHeartbeat root "retired" Dead
    writeCursor root "unknown" 0
    writeCursor root "busy" 3
    now <- getCurrentTime
    pid <- getProcessID
    (_, _, _, ph) <- createProcess (proc "sleep" ["0.01"])
    mpid <- getPid ph
    _ <- waitForProcess ph
    case mpid of
      Nothing -> assert "status oracle acquired a child pid" False
      Just deadPid ->
        TIO.writeFile
          (hbPath root "crashed")
          ("working " <> T.pack (iso8601Show now) <> " " <> T.pack (show deadPid) <> "\n")
    TIO.writeFile
      (hbPath root "parked")
      ("idle " <> T.pack (iso8601Show (addUTCTime (-7200) now)) <> " " <> T.pack (show pid) <> "\n")
    before <- readFileStrict (root </> "log.jsonl")
    cursorBefore <- readCursor root "busy"
    plain <- captureStatus root (Depth 1)
    census <- captureStatus root (Depth 0)
    detailed <- captureStatus root (Depth 2)
    after <- readFileStrict (root </> "log.jsonl")
    cursorAfter <- readCursor root "busy"
    let header = "🟣 1 🟢 1 🟡 1 🔴 1 ⚫ 1 ⚪ 3 | last [#3]"
    assert "plain census has exact circles, counts, and last anchor" $
      take 1 (T.lines plain) == [header]
    assert "plain rows carry circle, directed unread, and last post" $
      "🟣 busy (1) post [#3]" `elem` T.lines plain
    assert "explicitly retired membership remains visible" $
      "⚫ retired (0) post [#0]" `elem` T.lines plain
    assert "a participant without a heartbeat is non-fab" $
      "⚪ participant (0) post [#1]" `elem` T.lines plain
    assert "a cursor-only name is non-fab" $
      "⚪ unknown (0) no posts" `elem` T.lines plain
    assert "a sender without a heartbeat is non-fab" $
      "⚪ alice (0) post [#3]" `elem` T.lines plain
    assert "status contains the census and all eight members exactly once" $ length (T.lines plain) == 9
    assert "the cursor summary and repeated state prose are gone" $
      not ("cursor summary" `T.isInfixOf` plain)
        && not ("cursor [#" `T.isInfixOf` plain)
        && not ("no heartbeat" `T.isInfixOf` plain)
        && not (" — idle" `T.isInfixOf` plain)
    assert "depth zero is exactly the census" $ T.lines census == [header]
    assert "depth two retains raw diagnostic evidence" $
      "    cursor: 3" `elem` T.lines detailed
        && any ("    hb: working " `T.isPrefixOf`) (T.lines detailed)
        && any ("    log: " `T.isPrefixOf`) (T.lines detailed)
    assert "status reads leave the log untouched" $ before == after
    assert "status reads leave cursors untouched" $ cursorBefore == cursorAfter
    retiredHeartbeat <- readHeartbeat root "retired"
    assert "status reads leave retirement evidence untouched" $
      case retiredHeartbeat of
        Just (Dead, _, _) -> True
        _ -> False
    removePathForcibly root

  -------------------------------------------------------------------------
  -- READY is a pure reader over the log, not a second task store.
  -------------------------------------------------------------------------
  putStrLn "bus task READY view"
  do
    let stored i f audience ancestors text = case parseTimeText "2026-10-28T00:00:00" of
          Just ts -> Stamped ts (testPost i [f] audience ancestors text)
          Nothing -> error "bad READY fixture timestamp"
        readyIds = map (stamp . stamped) . readyPosts defaultProtocol
        posts =
          [ stored 0 "moka" [] [] "TASK · open offer",
            stored 1 "moka" [] [] "TASK · claimed offer",
            stored 2 "mucho" ["moka"] [1] "CLAIM · task 1",
            stored 3 "moka" ["mucho"] [] "TASK · assigned work",
            stored 4 "moka" [] [] "TASK · completed offer",
            stored 5 "mucho" ["moka"] [4] "CLAIM · task 4",
            stored 6 "mucho" ["moka"] [4] "DONE · task 4",
            stored 7 "moka" [] [] "TASK · blocked offer",
            stored 8 "moka" [] [] "LINK · 0 blocks 7",
            stored 9 "moka" [] [] "TASK · resolved offer",
            stored 10 "moka" ["mucho"] [] "TASK · assigned blocker",
            stored 11 "mucho" ["moka"] [10] "DONE · task 10",
            stored 12 "moka" [] [] "LINK · 10 blocks 9",
            stored 13 "mucho" ["moka"] [0] "NOTE · unrelated reply",
            stored 14 "moka" [] [] "TASKED · malformed prose",
            stored 15 "moka" [] [] "LINK · malformed dependency"
          ]
    assert "READY contains only unclaimed open offers with resolved blockers" $ readyIds posts == [0, 9]
    assert "a CLAIM removes an open offer" $ 1 `notElem` readyIds posts
    assert "a directed TASK is assigned rather than READY" $ 3 `notElem` readyIds posts
    assert "an owner DONE removes an open offer" $ 4 `notElem` readyIds posts
    assert "an incomplete blocker withholds READY" $ 7 `notElem` readyIds posts
    assert "a completed blocker releases READY" $ 9 `elem` readyIds posts
    assert "unrelated replies and malformed prose do not change READY" $ readyIds posts == readyIds (take 13 posts)

  do
    let stored i f audience ancestors text = case parseTimeText "2026-10-28T00:00:00" of
          Just ts -> Stamped ts (testPost i [f] audience ancestors text)
          Nothing -> error "bad custom protocol fixture timestamp"
        custom =
          defaultProtocol
            { protocolTaskWord = "ASK",
              protocolClaimWord = "MINE",
              protocolDoneWord = "FIN",
              protocolLinkWord = "DEP",
              protocolLinkSeparator = "=",
              protocolLinkVerb = "needs",
              protocolAddressPrefix = "%",
              protocolAddressTerminator = "="
            }
        customReadyIds = map (stamp . stamped) . readyPosts custom
        posts =
          [ stored 50 "moka" [] [] "ASK open",
            stored 51 "moka" [] [] "ASK claimed",
            stored 52 "mucho" ["moka"] [51] "%moka= MINE accepted",
            stored 53 "moka" [] [] "ASK completed",
            stored 54 "mucho" ["moka"] [53] "MINE completed",
            stored 55 "mucho" ["moka"] [53] "FIN completed",
            stored 56 "moka" [] [] "ASK blocked",
            stored 57 "moka" [] [] "DEP = 50 needs 56",
            stored 58 "moka" [] [] "ASK resolved",
            stored 59 "moka" ["mucho"] [] "ASK assigned blocker",
            stored 60 "mucho" ["moka"] [59] "FIN blocker",
            stored 61 "moka" [] [] "DEP = 59 needs 58"
          ]
    assert "a supplied protocol owns kinds, link tokens, and announcement addresses" $
      customReadyIds posts == [50, 58]
    assert "custom controls are not silently accepted by the default protocol" $
      map (stamp . stamped) (readyPosts defaultProtocol posts) == []
    assert "default kind matching remains exact and case-sensitive" $
      null (readyPosts defaultProtocol [stored 62 "moka" [] [] "task lower", stored 63 "moka" [] [] "Task title"])

  do
    let stored i f audience ancestors text = case parseTimeText "2026-10-28T00:00:00" of
          Just ts -> Stamped ts (testPost i [f] audience ancestors text)
          Nothing -> error "bad READY conflict fixture timestamp"
        readyIds = map (stamp . stamped) . readyPosts defaultProtocol
        posts =
          [ stored 20 "moka" [] [] "TASK · contested blocker",
            stored 21 "mucho" ["moka"] [20] "CLAIM · task 20",
            stored 22 "stinky" ["moka"] [20] "CLAIM · task 20",
            stored 23 "stinky" ["moka"] [20] "DONE · task 20",
            stored 24 "moka" [] [] "TASK · dependent offer",
            stored 25 "moka" [] [] "LINK · 20 blocks 24"
          ]
    assert "a later claimer cannot complete the first claimer's task" $ readyIds posts == []
    assert "the first claimer's DONE resolves the dependent offer" $
      readyIds (posts <> [stored 26 "mucho" ["moka"] [20] "DONE · task 20"]) == [24]

  do
    let stored i f audience ancestors text = case parseTimeText "2026-10-28T00:00:00" of
          Just ts -> Stamped ts (testPost i [f] audience ancestors text)
          Nothing -> error "bad ancestry fixture timestamp"
        readyIds = map (stamp . stamped) . readyPosts defaultProtocol
        offer = stored 30 "moka" [] [] "TASK · parcel alpha"
        claimInside = stored 31 "mucho" ["moka"] [30] "CLAIM · parcel alpha"
        claimOutside = stored 31 "mucho" ["moka"] [] "CLAIM · parcel alpha"
        dependent = stored 32 "moka" [] [] "TASK · dependent parcel"
        dependency = stored 33 "moka" [] [] "LINK · 30 blocks 32"
        doneInside = stored 34 "mucho" ["moka"] [30] "DONE · parcel alpha"
        doneOutside = stored 34 "mucho" ["moka"] [] "DONE · parcel alpha"
        withDone donePost = [offer, claimInside, dependent, dependency, donePost]
        namesPostAndOffer warning =
          "post 31" `T.isInfixOf` warning
            && "offer 30" `T.isInfixOf` warning
            && "--thread 30" `T.isInfixOf` warning
    assert "an inside CLAIM removes its offer from READY" $
      readyIds [offer, claimInside] == []
    assert "an outside CLAIM leaves its offer READY" $
      readyIds [offer, claimOutside] == [30]
    assert "an inside CLAIM earns no ancestry warning" $
      null (readyWarnings defaultProtocol [offer, claimInside])
    assert "an outside CLAIM names the post and resembling offer" $
      case readyWarnings defaultProtocol [offer, claimOutside] of
        [warning] -> namesPostAndOffer warning
        _ -> False
    assert "an unrelated outside CLAIM earns no spurious offer warning" $
      null (readyWarnings defaultProtocol [offer, stored 35 "mucho" ["moka"] [] "CLAIM · unrelated"])
    assert "an owner DONE inside the component releases a dependent offer" $
      readyIds (withDone doneInside) == [32]
    assert "an owner DONE outside the component leaves the dependent offer blocked" $
      readyIds (withDone doneOutside) == []
    assert "inside CLAIM and DONE earn no ancestry warnings beside another open offer" $
      null (readyWarnings defaultProtocol (withDone doneInside))
    assert "an outside DONE names its post and resembling offer" $
      case readyWarnings defaultProtocol (withDone doneOutside) of
        [warning] ->
          "post 34" `T.isInfixOf` warning
            && "offer 30" `T.isInfixOf` warning
            && "--thread 30" `T.isInfixOf` warning
        _ -> False
    assert "an addressed outside CLAIM is a claim, not a silent no-op" $
      case readyWarnings defaultProtocol [offer, stored 36 "mucho" ["moka"] [] "@moka: CLAIM · parcel alpha"] of
        [warning] ->
          "post 36" `T.isInfixOf` warning
            && "offer 30" `T.isInfixOf` warning
            && "--thread 30" `T.isInfixOf` warning
        _ -> False
    assert "the READY remedy names a command the same build has" $
      case readyWarnings defaultProtocol [offer, claimOutside] of
        [warning] ->
          "bus post --from mucho --thread 30 --body CLAIM" `T.isInfixOf` warning
            && not ("bus say" `T.isInfixOf` warning)
        _ -> False
    assert "the READY remedy says where to stand, since the default root is bus/ beneath the free-agent home" $
      case readyWarnings defaultProtocol [offer, claimOutside] of
        [warning] -> "from the bus root you queried" `T.isInfixOf` warning
        _ -> False

  -------------------------------------------------------------------------
  -- READY lint distance: a stray below its resembling offers must not
  -- underflow the Natural subtraction in the closest-id tie-break.
  -------------------------------------------------------------------------
  do
    let stored i f audience ancestors text = case parseTimeText "2026-10-28T00:00:00" of
          Just ts -> Stamped ts (testPost i [f] audience ancestors text)
          Nothing -> error "bad READY distance fixture timestamp"
        near = stored 42 "moka" [] [] "TASK · omega parcel"
        far = stored 43 "moka" [] [] "TASK · sigma parcel"
        below = [stored 41 "mucho" ["moka"] [] "DONE · omega sigma", near, far]
        above = [stored 44 "mucho" ["moka"] [] "DONE · omega sigma", near, far]
    belowOutcome <- try (evaluate (length (readyWarnings defaultProtocol below))) :: IO (Either SomeException Int)
    assert "a stray below its offers computes the lint without underflow" $
      case belowOutcome of
        Right 1 ->
          case readyWarnings defaultProtocol below of
            [warning] -> "post 41" `T.isInfixOf` warning && "offer 42" `T.isInfixOf` warning
            _ -> False
        _ -> False
    aboveOutcome <- try (evaluate (length (readyWarnings defaultProtocol above))) :: IO (Either SomeException Int)
    assert "a stray above its offers still picks the nearest id" $
      case aboveOutcome of
        Right 1 ->
          case readyWarnings defaultProtocol above of
            [warning] -> "post 44" `T.isInfixOf` warning && "offer 43" `T.isInfixOf` warning
            _ -> False
        _ -> False

  -------------------------------------------------------------------------
  -- Explicit post acts (M1a): runAgentLoop adds no inferred cause or ancestry.
  -- A handler that deliberately sets a thread keeps it; Q7 pins that path.
  -------------------------------------------------------------------------
  putStrLn "explicit post acts (M1a)"

  do
    root <- tempRoot "free-agent-m1a-ancestry"
    let path = root </> "log.jsonl"
        plant = do
          _ <- postLocal root (mkPost "human" ["m1a"] "ask")
          postLocal root (mkPost "human" ["m1a"] (markGlyph Landed))
    -- Pin the cursor to 0 up front (the Q7 idiom): fork-first + plant is
    -- a scheduling race under -threaded — if the plant wins, the seat's
    -- latestStamp cold-boot skips the script.
    writeCursor root "m1a" 0
    done <- newEmptyMVar
    _ <-
      forkIO $
        runTestAgent
          "m1a"
          ["m1a"]
          root
          Nothing
          ( \storedBatch ->
              ioTurn (pure [mkPost "m1a" (from (addressed (stamped (stamped stored)))) ("ack: " <> post (stamped (stamped stored))) | stored <- storedBatch])
          )
          >> putMVar done ()
    _ <- plant
    takeMVar done
    content <- TIO.readFile path
    let parsed = mapMaybe (either (const Nothing) Just . decodeRow) (T.lines content)
        replies = [stamped s | s <- parsed, "m1a" `elem` from (addressed (stamped (stamped s)))]
    assert "M1a runAgentLoop does not infer ancestry for an explicit post act" $
      case replies of
        [r] -> post (stamped r) == "ack: ask" && to (edged (stamped r)) == []
        _ -> False
    removePathForcibly root

  -------------------------------------------------------------------------
  -- Whole-batch delivery and transaction recovery over real bus files.
  -------------------------------------------------------------------------
  putStrLn "batch delivery and transaction recovery"

  -- Two backlog posts cause one quiet turn. After its cursor commits, one live
  -- post causes a second turn whose batch is a singleton. Neither turn posts.
  do
    root <- tempRoot "free-agent-batch-quiet"
    writeCursor root "batch" 0
    _ <- postLocal root (mkPost "human" ["batch"] "one")
    _ <- postLocal root (mkPost "human" ["batch"] "two")
    seen <- newIORef ([] :: [[Stamp]])
    done <- newEmptyMVar
    _ <-
      forkIO $
        runTestAgent
          "batch"
          ["batch"]
          root
          Nothing
          ( \storedBatch -> do
              modifyIORef' seen (map (stamp . stamped) storedBatch :)
              ioTurn (pure [])
          )
          >> putMVar done ()
    let awaitCursor target remaining = do
          current <- readCursor root "batch"
          if current == target
            then pure ()
            else
              if remaining <= (0 :: Int)
                then error "timed out waiting for the quiet batch cursor"
                else threadDelay 10000 >> awaitCursor target (remaining - 1)
    awaitCursor 2 500
    _ <- postLocal root (mkPost "human" ["batch"] "three")
    _ <- postLocal root (mkPost "human" ["batch"] (markGlyph Landed))
    takeMVar done
    batches <- reverse <$> readIORef seen
    cursor <- readCursor root "batch"
    transaction <- readTransaction root "batch"
    content <- TIO.readFile (root </> "log.jsonl")
    let parsed = mapMaybe (either (const Nothing) Just . decodeRow) (T.lines content)
        publications = [stamped s | s <- parsed, "batch" `elem` from (addressed (stamped (stamped s)))]
    assert "backlog drains into one turn and live singleton delivery is a batch of one" $
      batches == [[0, 1], [2]]
    assert "quiet turns write the transaction before advancing past the batch" $
      transaction == Just 3 && cursor == 4 && null publications
    removePathForcibly root

  -- A failed delivery leaves no commit evidence and the retry is handed the
  -- same whole batch. A batch that fails twice is committed as a skip instead
  -- (Axioma.Interrupt Z2 owns that witness), so what is measured here is the
  -- atomicity of the attempts made before that decision.
  do
    root <- tempRoot "free-agent-batch-retry"
    writeCursor root "recover" 0
    _ <- postLocal root (mkPost "human" ["recover"] "one")
    _ <- postLocal root (mkPost "human" ["recover"] "two")
    _ <- postLocal root (mkPost "human" ["recover"] (markGlyph Landed))
    seen <- newIORef ([] :: [[Stamp]])
    attempts <- newIORef (0 :: Int)
    afterFailure <- newIORef (Nothing :: Maybe (Stamp, Maybe Stamp))
    done <- newEmptyMVar
    _ <-
      forkIO $
        runTestAgent
          "recover"
          ["recover"]
          root
          Nothing
          ( \storedBatch -> do
              modifyIORef' seen (map (stamp . stamped) storedBatch :)
              n <- readIORef attempts
              writeIORef attempts (n + 1)
              if n == 0
                then ioTurn (error "handler exploded")
                else do
                  -- What the failed attempt left behind, read before the retry
                  -- touches anything.
                  c <- readCursor root "recover"
                  t <- readTransaction root "recover"
                  writeIORef afterFailure (Just (c, t))
                  ioTurn (pure [])
          )
          >> putMVar done ()
    takeMVar done
    batches <- reverse <$> readIORef seen
    tries <- readIORef attempts
    left <- readIORef afterFailure
    cursor <- readCursor root "recover"
    transaction <- readTransaction root "recover"
    assert "a failed delivery leaves the batch and no commit evidence behind" $
      left == Just (0, Nothing) && tries == 2
    assert "the retry is presented the same whole batch" $
      batches == [[0, 1], [0, 1]]
    assert "the retried batch then commits once, transaction before cursor" $
      cursor == 3 && transaction == Just 2
    -- A completed batch is not presented again: the only new post is the
    -- control mark that stops the loop.
    _ <- postLocal root (mkPost "human" ["recover"] (markGlyph Landed))
    restarted <- newEmptyMVar
    _ <-
      forkIO $
        runTestAgent
          "recover"
          ["recover"]
          root
          Nothing
          ( \storedBatch -> do
              modifyIORef' seen (map (stamp . stamped) storedBatch :)
              ioTurn (pure [])
          )
          >> putMVar restarted ()
    takeMVar restarted
    batchesAfter <- reverse <$> readIORef seen
    assert "a completed batch is not presented again on restart" $
      batchesAfter == [[0, 1], [0, 1]]
    removePathForcibly root

  -- This is the exact durable state left by a crash after .transaction and
  -- before the cursor write: recovery finishes the cursor without a new turn.
  do
    root <- tempRoot "free-agent-transaction-recovery"
    writeCursor root "marked" 0
    _ <- postLocal root (mkPost "human" ["marked"] "one")
    _ <- postLocal root (mkPost "human" ["marked"] "two")
    _ <- postLocal root (mkPost "human" ["marked"] (markGlyph Landed))
    writeTransaction root "marked" 2
    invocations <- newIORef (0 :: Int)
    done <- newEmptyMVar
    _ <-
      forkIO $
        runTestAgent
          "marked"
          ["marked"]
          root
          Nothing
          (\_ -> ioTurn (modifyIORef' invocations (+ 1) >> pure []))
          >> putMVar done ()
    takeMVar done
    invocationCount <- readIORef invocations
    cursor <- readCursor root "marked"
    assert "a transaction ahead of its cursor recovers without repeating the agent turn" $
      invocationCount == 0 && cursor == 3
    removePathForcibly root

  -- An incoming 🔴 relayed to the pitboss cites the escalation it answers.
  do
    root <- tempRoot "free-agent-m1a-relay"
    let path = root </> "log.jsonl"
    -- Pin the cursor to 0 up front (the Q7 idiom; see the ancestry test).
    writeCursor root "m1r" 0
    done <- newEmptyMVar
    -- The 🔴 is control: the handler must never run (it would error and
    -- post a second escalation, breaking the singleton assertion below).
    _ <-
      forkIO $
        runTestAgent
          "m1r"
          ["m1r"]
          root
          (Just (QuiesceConfig 3 "boss" 1_000_000))
          ( \_ ->
              ioTurn (error "handler should never run on an escalation mark")
          )
          >> putMVar done ()
    _ <- postLocal root (mkPost "human" ["m1r"] (markGlyph Escalate))
    takeMVar done
    content <- TIO.readFile path
    let parsed = mapMaybe (either (const Nothing) Just . decodeRow) (T.lines content)
        relays =
          [ stamped s
          | s <- parsed,
            "m1r" `elem` from (addressed (stamped (stamped s))),
            to (addressed (stamped (stamped s))) == ["boss"]
          ]
    assert "M1a the escalation relay to the pitboss cites the ask" $
      case relays of
        [r] -> to (edged (stamped r)) == [0] && "escalation received" `T.isInfixOf` post (stamped r)
        _ -> False
    removePathForcibly root

  -------------------------------------------------------------------------
  -- The seam (Q7): one deterministic seat, two machines.
  --
  -- The same index-citing seat runs through the pure calculus 'loop'
  -- and through the operational 'runAgentLoop'. Both handlers deliberately
  -- cite the parent's id; the operational runner preserves that explicit
  -- ancestry without inferring another cause. The final logs must be the SAME
  -- [Post [] Text Text] once stamps are stripped — no modulo left in the
  -- comparison.
  --
  -- Counterexamples this pins: a runner that drops or rewrites deliberate
  -- ancestry, a cold-boot cursor that skips the script (the seat answers
  -- nothing), a seat that answers the halt mark, and a silent pair of empty
  -- logs (the non-triviality clause).
  -------------------------------------------------------------------------
  putStrLn "the seam (Q7)"
  do
    let seatName = "q7" :: Text
        -- Pure side: the tape sees the whole addressed history
        -- (post-step observation), so the parent's log index is
        -- length hist - 1.  Halt marks are control: silence, and the
        -- loop quiesces.
        q7Seat :: [Post [] Text Text] -> [Pending Text Text]
        q7Seat hist =
          let p = case hist of
                (x : _) -> x
                [] -> error "Q7: empty history"
           in case controlMark p of
                Just m
                  | isHalt m -> []
                _ -> [\newStamp -> testPost newStamp [seatName] (from (addressed (stamped p))) [stamp p] ("ack: " <> post (stamped p))]
        agent = cellToAgent (tape q7Seat) :: PureAgent [Post [] Text Text] (Post [] Text Text) [Pending Text Text]
        a = mkPost "human" [seatName] "one"
        b = mkPost "human" [seatName] "two"
        c = mkPost "human" [seatName] "three"
        stopper = mkPost "human" [seatName] (markGlyph Landed)
        -- The pure log is newest-first; reversing it gives the operational
        -- driver's oldest-first timeline.
        (_, pureLog, _) = loop [(seatName, agent)] [stopper 3, c 2, b 1, a 0]
        pureTimeline = reverse (filter (\p -> deliversTo p ["human", seatName]) pureLog)
    -- Operational side: the cursor is pinned to 0 up front — the
    -- cold-boot default (latestStamp) would skip the script, which is
    -- exactly the divergence this test exists to catch.
    root <- tempRoot "free-agent-q7-seam"
    let logPath = root </> "log.jsonl"
    writeCursor root seatName 0
    -- The pure calculus feeds 'loop' the entire tape in one batch: the
    -- seat sees all four asks at once (replies carry ask-indices, not
    -- file ids) and the acks come out only at the end. The operational
    -- driver must reproduce exactly that shape: start the seat inside
    -- the first postLocal's flock window (before it appends) and gate
    -- it on the full plant, so the gap-drain cannot see a partial
    -- script — it either runs before any line exists (the watcher then
    -- delivers everything) or after the whole append. A fork-first or
    -- turn-taking driver is a scheduling race under -threaded.
    done <- newEmptyMVar
    planted <- newEmptyMVar
    _ <- postLocal root a
    _ <-
      forkIO $ do
        takeMVar planted
        runTestAgent
          seatName
          [seatName]
          root
          Nothing
          ( \storedBatch ->
              ioTurn
                ( pure
                    [ \newStamp ->
                        testPost
                          newStamp
                          [seatName]
                          (from (addressed (stamped (stamped stored))))
                          [stamp (stamped stored)]
                          ("ack: " <> post (stamped (stamped stored)))
                    | stored <- storedBatch
                    ]
                )
          )
        putMVar done ()
    _ <- postLocal root b
    _ <- postLocal root c
    _ <- postLocal root stopper
    putMVar planted ()
    takeMVar done
    content <- readFileStrict logPath
    let fileLog = map stamped (mapMaybe (either (const Nothing) Just . decodeRow) (T.lines content))
    assert "Q7 the run produced the full script plus replies (no silent pair)" $
      length fileLog == 7 && length pureTimeline == 7
    assert "Q7 the seam: loop and runAgentLoop give the same final log modulo stamps" $
      pureTimeline == fileLog
    removePathForcibly root

  putStrLn "explicit reply acts"
  do
    root <- tempRoot "free-agent-reply-act"
    writeCursor root "quiet" 0
    done <- newEmptyMVar
    _ <-
      forkIO $
        runTestAgent
          "quiet"
          ["quiet"]
          root
          Nothing
          (\_ -> ioTurn (pure (replyAct defaultProtocol "quiet" "LOCAL\nplain local response")))
          >> putMVar done ()
    _ <- postLocal root (mkPost "human" ["quiet"] "*(no post)*")
    _ <- postLocal root (mkPost "human" ["quiet"] (markGlyph Landed))
    takeMVar done
    content <- TIO.readFile (root </> "log.jsonl")
    let parsed = mapMaybe (either (const Nothing) Just . decodeRow) (T.lines content)
        replies = [stamped s | s <- parsed, "quiet" `elem` from (addressed (stamped (stamped s)))]
    assert "LOCAL response text publishes no reply act" $ replies == []
    let acts = map ($ 0) (replyAct defaultProtocol "quiet" "@human: acknowledged")
    assert "an addressed response publishes without inferred ancestry or extra audience" $
      case acts of
        [reply] ->
          to (addressed (stamped reply)) == ["human"]
            && post (stamped reply) == "acknowledged"
            && to (edged (stamped reply)) == []
        _ -> False
    removePathForcibly root

  putStrLn "runner delivery refusal"
  do
    root <- tempRoot "free-agent-runner-refusal"
    writeCursor root "bounded" 0
    grant <- newDeliveryGrant 0
    invocations <- newIORef (0 :: Int)
    done <- newEmptyMVar
    _ <-
      forkIO $
        runAgentLoop
          "bounded"
          ["bounded"]
          root
          Nothing
          grant
          (\_ -> ioTurn (modifyIORef' invocations (+ 1) >> pure []))
          >> putMVar done ()
    _ <- postLocal root (mkPost "human" ["bounded"] "must not invoke")
    takeMVar done
    invocationCount <- readIORef invocations
    cursor <- readCursor root "bounded"
    assert "an exhausted runner grant invokes no backend and leaves the cursor" $
      invocationCount == 0 && cursor == 0
    removePathForcibly root

  putStrLn "bus post --thread"
  do
    root <- tempRoot "free-agent-post-flags"
    _ <- postLocal root (mkPost "human" ["seat"] "parent")
    let parseFlags = execParserPure defaultPrefs (info (busParser defaultProtocol) mempty)
    assert "post --thread reaches the command record" $
      case parseFlags ["post", "--root", root, "--from", "seat", "--body", "reply", "--thread", "0"] of
        Success (PostCommand _ (Just "seat") _ (Just "reply") (Just 0)) -> True
        _ -> False
    assert "post without --thread stays a root" $
      case parseFlags ["post", "--root", root, "--from", "seat", "--body", "reply"] of
        Success (PostCommand _ _ _ _ Nothing) -> True
        _ -> False
    assert "post rejects the removed --channel flag" $
      case parseFlags ["post", "--root", root, "--from", "seat", "--body", "reply", "--channel", "ops"] of
        Failure _ -> True
        _ -> False
    -- `bus say` was removed: post is the surviving command, and it takes the
    -- piped body say used to take (the parser allows --from with no --body).
    assert "bus say is gone from the interface" $
      case parseFlags ["say", "--root", root, "--from", "seat", "--to", "human", "hello"] of
        Failure _ -> True
        _ -> False
    assert "post accepts --from with no --body, which is the piped-body form" $
      case parseFlags ["post", "--root", root, "--from", "seat", "--to", "human"] of
        Success (PostCommand _ (Just "seat") ["human"] Nothing Nothing) -> True
        _ -> False
    assert "post --help names --thread and not --channel" $
      case parseFlags ["post", "--help"] of
        Failure f ->
          let (msg, _) = renderFailure f "free-agent"
           in "--thread" `T.isInfixOf` T.pack msg && not ("--channel" `T.isInfixOf` T.pack msg)
        _ -> False
    freeAgentBin <- seatBinary
    (commaCode, _, _) <-
      readProcessWithExitCode
        freeAgentBin
        ["bus", "post", "--root", root, "--from", "seat", "--to", "a,b", "--body", "comma recipient"]
        ""
    afterComma <- TIO.readFile (root </> "log.jsonl")
    assert "bus post accepts a recipient containing a comma" $ commaCode == ExitSuccess
    assert "the comma recipient lands unchanged" $
      fmap (to . addressed . stamped . stamped) (decodeRow (last (T.lines afterComma))) == Right ["a,b"]
    (emptyCode, _, _) <-
      readProcessWithExitCode
        freeAgentBin
        ["bus", "post", "--root", root, "--from", "seat", "--to", "", "--body", ""]
        ""
    afterEmpty <- TIO.readFile (root </> "log.jsonl")
    assert "bus post accepts an empty recipient and body" $ emptyCode == ExitSuccess
    assert "the empty recipient and body land unchanged" $
      fmap (\p -> (to (addressed (stamped (stamped p))), post (stamped (stamped p)))) (decodeRow (last (T.lines afterEmpty))) == Right ([""], "")
    runBusCommand defaultProtocol (PostCommand root (Just "seat") ["ops"] (Just "reply") (Just 0))
    content <- TIO.readFile (root </> "log.jsonl")
    let landed = map stamped (mapMaybe (either (const Nothing) Just . decodeRow) (T.lines content))
        replyPost = last landed
    assert "post --thread stores one ancestry edge to the named post" $
      to (edged (stamped replyPost)) == [0]
    assert "post delivers to its audience and not to its sender" $
      deliversTo replyPost ["ops"] && not (deliversTo replyPost ["seat"])
    -- One rule for every post: the parent must exist.
    present <- checkThreadId root 0
    missing <- checkThreadId root 99
    assert "the shared --thread rule accepts an existing id and refuses a typo" $
      present == Right () && case missing of Left _ -> True; Right _ -> False
    let jsonPost = mkPost "a" ["old"] "body" 0
    assert "no thread flag leaves a JSON post untouched" $
      applyThreadFlag Nothing jsonPost == jsonPost
    assert "a thread flag sets one edge without changing the audience" $
      to (edged (stamped (applyThreadFlag (Just 4) jsonPost))) == [4]
        && to (addressed (stamped (applyThreadFlag (Just 4) jsonPost))) == ["old"]
    removePathForcibly root
