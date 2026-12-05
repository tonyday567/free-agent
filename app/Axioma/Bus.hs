{-# LANGUAGE OverloadedStrings #-}

-- | File-log and CLI witnesses.
module Axioma.Bus
  ( busTopic,
  )
where

import Axioma.Common (assert, pendingPost, tempRoot)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..))
import Circuit.Parser.Framing (RowError (..), decodeRow)
import Circuit.Post (Post (..), deliversTo)
import Circuit.Post.Graph (nextStamp, toPosts)
import Control.Exception (SomeException, bracket, evaluate, try)
import Data.Either (isLeft)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, getCurrentTime, parseTimeM)
import Data.Time.Format.ISO8601 (iso8601Show)
import Free.Agent.Bus (decodeLogStrict, initialiseStamper, postLocal, readFileStrict, readLogStrict, stamperBody, stamperGraph)
import Free.Agent.Bus.Cli (BusCommand (..), Depth (..), SeatCircle (..), Since (..), applyEdgeFlag, busParser, checkEdgeId, readyPosts, readyWarnings, runBusCommand, runStatus, seatCircle)
import Free.Agent.Bus.File (readCursor, writeCursor)
import Free.Agent.Bus.Heartbeat (HbState (..), hbPath, parseHb, readHeartbeat, writeHeartbeat)
import Free.Agent.Protocol (Protocol (..), defaultProtocol)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Numeric.Natural (Natural)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info, renderFailure)
import System.Directory (removePathForcibly)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, hFlush, stdout, withFile)
import System.Posix.Process (getProcessID)
import System.Process (createProcess, getPid, proc, waitForProcess)

parseTimeText :: Text -> Maybe UTCTime
parseTimeText = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S" . T.unpack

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

busTopic :: IO ()
busTopic = do
  putStrLn "incremental JSONL stamper"
  do
    root <- tempRoot "free-agent-incremental-stamper"
    _ <- postLocal root (pendingPost ["seed"] ["seat"] "seed")
    initial <- initialiseStamper root
    let machine = stamperBody root
    committed <- runK (commit machine) (initial, pendingPost ["alice"] ["seat"] "one")
    (observed, graph) <- runK (emit machine) committed
    assert "incremental commits extend an initialised graph" $
      nextStamp (stamperGraph observed) == 2
        && map (snd . post) (toPosts graph) == ["seed", "one"]
    _ <- postLocal root (pendingPost ["external"] ["seat"] "external")
    (refreshed, externalGraph) <- runK (emit machine) observed
    assert "emit independently reconciles an external append" $
      nextStamp (stamperGraph refreshed) == 3
        && map (snd . post) (toPosts externalGraph) == ["seed", "one", "external"]
    final <- runK (commit machine) (refreshed, pendingPost ["bob"] ["seat"] "two")
    disk <- readLogStrict (root </> "log.jsonl")
    assert "the incremental graph and complete JSONL log agree" $
      nextStamp (stamperGraph final) == 4
        && toPosts (stamperGraph final) == [fmap (ts,) p | (ts, p) <- disk]
    removePathForcibly root

  -------------------------------------------------------------------------
  -- Decode failures: a malformed row is named, not silently dropped (B12).
  -------------------------------------------------------------------------
  putStrLn "bus malformed-row decode"
  do
    let line0 = "{\"id\":0,\"ts\":\"2026-11-12T05:00:00\",\"from\":\"a\",\"to\":[\"b\"],\"edge\":[],\"post\":\"hi\"}\n"
        bad = "{\"id\":1,\"ts\":\"2026-08-07T01:01:14.369092+00:00\",\"from\":\"a\",\"to\":[\"b\"],\"edge\":[],\"post\":\"x\"}\n"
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
    TIO.writeFile (cliRoot </> "log.jsonl") ("{\"id\":0,\"ts\":\"BROKEN\",\"from\":\"a\",\"to\":[\"b\"],\"edge\":[],\"post\":\"x\"}\n")
    refused <- try @SomeException (runBusCommand defaultProtocol (ReadCommand cliRoot ["b"] (Just (SinceId 0)) Nothing (Depth 2)))
    assert "a malformed row makes bus read exit non-zero" (isLeft refused)
    removePathForcibly cliRoot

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
    _ <- postLocal root (pendingPost ["retired"] [] "retired historical evidence")
    _ <- postLocal root (pendingPost ["participant"] [] "participant historical evidence")
    _ <- postLocal root (pendingPost ["alice"] ["busy"] "old mail")
    _ <- postLocal root (pendingPost ["alice"] ["busy"] "new mail")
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
          Just ts -> (ts, Post i [f] audience ancestors text)
          Nothing -> error "bad READY fixture timestamp"
        readyIds = map (stamp . snd) . readyPosts defaultProtocol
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
          Just ts -> (ts, Post i [f] audience ancestors text)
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
        customReadyIds = map (stamp . snd) . readyPosts custom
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
      map (stamp . snd) (readyPosts defaultProtocol posts) == []
    assert "default kind matching remains exact and case-sensitive" $
      null (readyPosts defaultProtocol [stored 62 "moka" [] [] "task lower", stored 63 "moka" [] [] "Task title"])

  do
    let stored i f audience ancestors text = case parseTimeText "2026-10-28T00:00:00" of
          Just ts -> (ts, Post i [f] audience ancestors text)
          Nothing -> error "bad READY conflict fixture timestamp"
        readyIds = map (stamp . snd) . readyPosts defaultProtocol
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
          Just ts -> (ts, Post i [f] audience ancestors text)
          Nothing -> error "bad ancestry fixture timestamp"
        readyIds = map (stamp . snd) . readyPosts defaultProtocol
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
            && "--edge 30" `T.isInfixOf` warning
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
            && "--edge 30" `T.isInfixOf` warning
        _ -> False
    assert "an addressed outside CLAIM is a claim, not a silent no-op" $
      case readyWarnings defaultProtocol [offer, stored 36 "mucho" ["moka"] [] "@moka: CLAIM · parcel alpha"] of
        [warning] ->
          "post 36" `T.isInfixOf` warning
            && "offer 30" `T.isInfixOf` warning
            && "--edge 30" `T.isInfixOf` warning
        _ -> False
    assert "the READY remedy names a command the same build has" $
      case readyWarnings defaultProtocol [offer, claimOutside] of
        [warning] ->
          "bus post --from mucho --edge 30 --post CLAIM" `T.isInfixOf` warning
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
          Just ts -> (ts, Post i [f] audience ancestors text)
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

  putStrLn "bus post --edge"
  do
    root <- tempRoot "free-agent-post-flags"
    _ <- postLocal root (pendingPost ["human"] ["seat"] "parent")
    let parseFlags = execParserPure defaultPrefs (info (busParser defaultProtocol) mempty)
    assert "post --edge reaches the command record" $
      case parseFlags ["post", "--root", root, "--from", "seat", "--post", "reply", "--edge", "0"] of
        Success (PostCommand _ (Just "seat") _ (Just "reply") [0]) -> True
        _ -> False
    assert "post accepts repeated --edge flags" $
      case parseFlags ["post", "--root", root, "--from", "seat", "--post", "reply", "--edge", "0", "--edge", "1"] of
        Success (PostCommand _ _ _ _ [0, 1]) -> True
        _ -> False
    assert "post without --edge stays a root" $
      case parseFlags ["post", "--root", root, "--from", "seat", "--post", "reply"] of
        Success (PostCommand _ _ _ _ []) -> True
        _ -> False
    assert "post rejects the removed --channel flag" $
      case parseFlags ["post", "--root", root, "--from", "seat", "--post", "reply", "--channel", "ops"] of
        Failure _ -> True
        _ -> False
    assert "post rejects the removed --body and --thread flags" $
      case ( parseFlags ["post", "--root", root, "--from", "seat", "--body", "reply"],
             parseFlags ["post", "--root", root, "--from", "seat", "--post", "reply", "--thread", "0"]
           ) of
        (Failure _, Failure _) -> True
        _ -> False
    -- `bus say` was removed: post is the surviving command, and it takes the
    -- piped content say used to take (the parser allows --from with no --post).
    assert "bus say is gone from the interface" $
      case parseFlags ["say", "--root", root, "--from", "seat", "--to", "human", "hello"] of
        Failure _ -> True
        _ -> False
    assert "post accepts --from with no --post, which is the piped-content form" $
      case parseFlags ["post", "--root", root, "--from", "seat", "--to", "human"] of
        Success (PostCommand _ (Just "seat") ["human"] Nothing []) -> True
        _ -> False
    assert "post --help names --post and --edge without the removed flags" $
      case parseFlags ["post", "--help"] of
        Failure f ->
          let msg = T.pack (fst (renderFailure f "free-agent"))
           in all (`T.isInfixOf` msg) ["--post", "--edge"]
                && all (not . (`T.isInfixOf` msg)) ["--channel", "--body", "--thread"]
        _ -> False
    runBusCommand defaultProtocol (PostCommand root (Just "seat") ["ops"] (Just "reply") [0])
    content <- TIO.readFile (root </> "log.jsonl")
    let landed = map snd (mapMaybe (either (const Nothing) Just . decodeRow) (T.lines content))
        replyPost = last landed
    assert "post --edge stores one ancestry edge to the named post" $
      edge replyPost == [0]
    assert "post delivers to its audience and not to its sender" $
      deliversTo replyPost ["ops"] && not (deliversTo replyPost ["seat"])
    present <- checkEdgeId root 0
    missing <- checkEdgeId root 99
    assert "the shared --edge rule accepts an existing id and refuses a typo" $
      present == Right () && case missing of Left _ -> True; Right _ -> False
    let jsonPost = pendingPost ["a"] ["old"] "content" 0 :: Post Natural [] Text Text
    assert "no edge flag leaves a JSON post untouched" $
      applyEdgeFlag [] jsonPost == jsonPost
    assert "an edge flag sets ancestry without changing the audience" $
      edge (applyEdgeFlag [4, 5] jsonPost) == [4, 5]
        && to (applyEdgeFlag [4, 5] jsonPost) == ["old"]
    removePathForcibly root
