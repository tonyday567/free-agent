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
import Control.Exception (SomeException, bracket, try)
import Control.Monad (when)
import Data.Either (isLeft)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import FreeAgent.Bus (BPost', OBusPost, Stamper, decodeRow)
import FreeAgent.Bus.Log (commitPost, commitPosts, loadLog, readFileStrict, readLogStrict)
import FreeAgent.Bus.State (BusState (..), defaultBusState, loadBusState, readCursorAll, saveBusState, writeCursor)
import FreeAgent.Cli.Bus (BusCommand (..), Depth (..), SeatCircle (..), Since (..), applyEdgeFlag, busParser, checkEdgeId, runBusCommand, runStatus, seatCircle, threadComponents)
import FreeAgent.Protocol.Heartbeat (Heartbeat (..), readHeartbeat, readRetirement, recordPid, writeRetirement)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info, renderFailure)
import System.Directory (removePathForcibly)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hClose, hFlush, stdout, withFile)
import System.Posix.Process (getProcessID)
import System.Process (createProcess, getPid, proc, waitForProcess)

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

  pure (concat [decodeChecks, heartbeatChecks, statusChecks, threadChecks, flagChecks, glyphChecks])
