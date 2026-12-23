{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE OverloadedStrings #-}

-- | free-agent bus CLI.
--
-- Subcommands:
--
--   post [ROOT] [--from NAME] [--to NAME]... [--post TEXT] [--edge ID]...
--   watch [ROOT] [NAME...] [--to NAME]... [--from NAME]... [--read-only] [--since ID]
--   notify [ROOT] NAME [NAME...] [--since ID]
--   read [ROOT] [NAME...] [--since ID | --cursor NAME] [--edge ID] [--depth 0|1|2]
--   inbox [ROOT] NAME [--mark-read] [--depth 0|1|2]
--   cursor [ROOT] get NAME
--   cursor [ROOT] set NAME ID
--   status [ROOT] [--depth 0|1|2]
--
-- @post@ is the only posting command: the content is @--post TEXT@ or piped on
-- stdin with @--from@, and a whole post line on stdin is the JSON mode where
-- the caller states its own ancestry. Recipients are named by repeatable @--to@.
--
-- @inbox@ is an address's unread view over the cursor in 'BusState'. A missing
-- cursor starts at zero. Standalone mutations apply a transition to the latest
-- @state.json@ under one exclusive read-modify-write lock.
--
-- @--since@ and @--cursor@ are alternatives, not a composition: both are
-- accepted alone (@--since ID@, @--cursor NAME@) and naming both fails, so
-- the help says so rather than leaving the "|" to be read as a combined
-- form.
--
-- @--depth@ selects the cascade: 0 is a census, 1 adds seat rows, 2 adds
-- pid, cursor, and last-post evidence. The depth is always an explicit
-- flag; the api never guesses the consumer.
--
-- @status@ probes pids in the supplied bus state and reads cursors and the
-- log: circle membership, directed unread counts, and last-post anchors.
module FreeAgent.Cli.Bus
  ( BusCommand (..),
    WatchSpec (..),
    Since (..),
    Depth (..),
    SeatCircle (..),
    applyEdgeFlag,
    busForward,
    busParser,
    checkEdgeId,
    depthOpt,
    newBusRefusal,
    runBusCommand,
    runStatus,
    seatCircle,
    threadComponents,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..))
import Circuit.Parser.Json (decodeJson)
import Control.Monad (forM_, unless, when)
import Data.Foldable (traverse_)
import Data.List (minimumBy, nub, sortOn)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..), comparing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import FreeAgent.Bus (BPost', BusPost, OBusPost, decodeOPost, deliversTo, encodeRow, readSince, stamperGraph, stamperPosts)
import FreeAgent.Bus.File (Flow (Continue), tailLog)
import FreeAgent.Bus.Log (commitPost, loadLog, readLogStrict)
import FreeAgent.Bus.Runner
  ( CallbackResult (..),
    RunnerNotification (..),
    RunnerStart (..),
    RunnerStop (..),
    RunnerTail (..),
    runRunnerTail,
  )
import FreeAgent.Bus.State
  ( BusState (..),
    loadBusState,
    modifyBusState,
    readCursor,
    readCursorAll,
    readCursorMaybe,
    registerNames,
    writeCursor,
  )
import FreeAgent.Cli.Config (busRootOpt)
import FreeAgent.Protocol.Heartbeat (Heartbeat (..), readHeartbeat, readRetirement, writeRetirement)
import Options.Applicative
import Bus.Post (Post (..), nextStamp, unStamped)
import System.Directory (createDirectoryIfMissing, doesFileExist, getCurrentDirectory)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, hIsTerminalDevice, stderr, stdin, stdout)

wirePost :: BPost' -> BusPost
wirePost = snd

-- | The one-generation deprecation alias: @free-agent bus …@ forwards to the
-- standalone @bus@ executable. Returns the arguments to hand to @bus@ when the
-- first argument is @bus@, and 'Nothing' otherwise.
busForward :: [String] -> Maybe [String]
busForward ("bus" : rest) = Just rest
busForward _ = Nothing

-- | Cascade depth: 0 is a census, 1 adds rows, 2 adds verbatim evidence.
newtype Depth = Depth Int
  deriving (Eq, Show)

data Since = SinceId Int | SinceCursor Text
  deriving (Show)

data WatchSpec = WatchSpec
  { watchNames :: [Text],
    watchTo :: [Text],
    watchFrom :: [Text],
    watchReadOnly :: Bool,
    watchSince :: Maybe Int
  }
  deriving (Eq, Show)

data BusCommand
  = PostCommand FilePath (Maybe Text) [Text] (Maybe Text) [Int]
  | NewCommand FilePath (Maybe Text) [Text] (Maybe Text)
  | WatchCommand FilePath WatchSpec
  | NotifyCommand FilePath [Text] (Maybe Int)
  | ReadCommand FilePath [Text] (Maybe Since) (Maybe Int) Depth
  | InboxCommand FilePath Text Bool Depth
  | RetireCommand FilePath Text
  | CursorGetCommand FilePath Text
  | CursorSetCommand FilePath Text Int
  | StatusCommand FilePath Depth
  deriving (Show)

-- ---------------------------------------------------------------------------
-- Parsers
-- ---------------------------------------------------------------------------

nameArg :: Parser Text
nameArg = argument (T.pack <$> str) (metavar "NAME" <> help "Agent name")

recipientReader :: ReadM Text
recipientReader = T.pack <$> str

namesArg :: Parser [Text]
namesArg =
  some
    ( argument
        (T.pack <$> str)
        (metavar "NAME..." <> help "Subscriber name(s)")
    )

depthOpt :: Depth -> Parser Depth
depthOpt dflt =
  option
    (eitherReader readDepth)
    ( long "depth"
        <> metavar "0|1|2"
        <> value dflt
        <> showDefault
        <> help "Cascade depth: 0 summary, 1 rows, 2 evidence"
    )
  where
    readDepth s = case reads s of
      [(n, "")] | n >= (0 :: Int) && n <= 2 -> Right (Depth n)
      _ -> Left ("expected 0, 1 or 2, got: " ++ s)

edgeOpt :: Parser (Maybe Int)
edgeOpt =
  optional
    ( option
        auto
        ( long "edge"
            <> metavar "ID"
            <> help "Ancestry post id"
        )
    )

edgesOpt :: Parser [Int]
edgesOpt =
  many
    ( option
        auto
        ( long "edge"
            <> metavar "ID"
            <> help "Ancestry post id (repeatable)"
        )
    )

-- | A non-empty @--edge@ list overrides JSON ancestry. Each named parent must
-- exist; raw JSON without a flag keeps its caller-stated ancestry unchanged.
applyEdgeFlag :: [Int] -> Post Int [] Text a -> Post Int [] Text a
applyEdgeFlag edgeIds p
  | null edgeIds = p
  | otherwise = p {edge = edgeIds}

checkEdgeId :: FilePath -> Int -> IO (Either Text ())
checkEdgeId root' eid = do
  exists <- doesFileExist (root' </> "log.jsonl")
  if not exists
    then pure (Right ())
    else do
      posts <- loadPosts (root' </> "log.jsonl")
      let ids = mapMaybe (node . snd) posts
      pure $
        if eid `elem` ids
          then Right ()
          else Left ("no post with id " <> T.pack (show eid) <> " — edges attach to an existing post")

-- | Start a bus: an empty log whose first row is the naming post.
newCmd :: Parser BusCommand
newCmd =
  NewCommand
    <$> busRootOpt
    <*> optional
      ( option
          (T.pack <$> str)
          (long "from" <> metavar "NAME" <> help "Author of post 0 (default: free-agent)")
      )
    <*> many
      ( option
          recipientReader
          (long "to" <> metavar "NAME" <> help "Audience of post 0 (repeatable; empty means unrouted)")
      )
    <*> optional
      ( option
          (T.pack <$> str)
          (long "post" <> metavar "TEXT" <> help "Contents of post 0 (default: stdin)")
      )

postCmd :: Parser BusCommand
postCmd =
  PostCommand
    <$> busRootOpt
    <*> optional
      ( option
          (T.pack <$> str)
          (long "from" <> metavar "NAME" <> help "Sender name")
      )
    <*> many
      ( option
          recipientReader
          (long "to" <> metavar "NAME" <> help "Recipient name (repeatable)")
      )
    <*> optional
      ( option
          (T.pack <$> str)
          (long "post" <> metavar "TEXT" <> help "Post content")
      )
    <*> edgesOpt

watchCmd :: Parser BusCommand
watchCmd = do
  root <- busRootOpt
  names <- many (argument (T.pack <$> str) (metavar "NAME..." <> help "Subscriber name(s) for the legacy registering form"))
  toNames <-
    many
      ( option
          recipientReader
          (long "to" <> metavar "NAME" <> help "Audience name (repeatable; composes with positional NAME...)")
      )
  fromNames <-
    many
      ( option
          recipientReader
          (long "from" <> metavar "NAME" <> help "Author filter (repeatable; absent accepts every author)")
      )
  readOnly <-
    switch
      ( long "read-only"
          <> help "Observe without writing state.json (skip subscription registration)"
      )
  since <-
    optional
      ( option
          auto
          ( long "since"
              <> metavar "ID"
              <> help "Replay from next-post ID (default: start at the committed tip; 0 replays the log)"
          )
      )
  pure (WatchCommand root (WatchSpec names toNames fromNames readOnly since))

notifyCmd :: Parser BusCommand
notifyCmd =
  NotifyCommand
    <$> busRootOpt
    <*> namesArg
    <*> optional
      ( option
          auto
          ( long "since"
              <> metavar "ID"
              <> help "Replay from next-post ID (default: start at the committed tip; 0 replays the log)"
          )
      )

readCmd :: Parser BusCommand
readCmd = do
  root <- busRootOpt
  names <- many (argument (T.pack <$> str) (metavar "NAME..." <> help "Subscriber name(s)"))
  since <- optional sinceParser
  edgeId <- edgeOpt
  depth <- depthOpt (Depth 2)
  pure (ReadCommand root names since edgeId depth)

inboxCmd :: Parser BusCommand
inboxCmd = do
  root <- busRootOpt
  name <- nameArg
  markRead <-
    switch
      ( long "mark-read"
          <> help "Advance NAME's cursor in the saved bus state (default: leave it alone)"
      )
  depth <- depthOpt (Depth 2)
  pure (InboxCommand root name markRead depth)

retireCmd :: Parser BusCommand
retireCmd = RetireCommand <$> busRootOpt <*> nameArg

-- | @--since@ and @--cursor@ are two independent options, and the parser
-- cannot accept them together: @option auto@ claims the token after
-- @--since@, so @--since --cursor NAME@ is read as @--since@ with the value
-- @--cursor@ and fails to parse it. The help is therefore the half that was
-- wrong — it left "|" to be read as a combined form — and it now states the
-- exclusion instead.
sinceParser :: Parser Since
sinceParser =
  ( SinceId
      <$> option
        auto
        ( long "since"
            <> metavar "ID"
            <> help "Only posts with id >= ID; an alternative to --cursor NAME, not a prefix of it"
        )
  )
    <|> ( SinceCursor . T.pack
            <$> strOption
              ( long "cursor"
                  <> metavar "NAME"
                  <> help "Only posts at or after NAME's cursor in the saved bus state"
              )
        )

cursorGetCmd :: Parser BusCommand
cursorGetCmd = CursorGetCommand <$> busRootOpt <*> nameArg

cursorSetCmd :: Parser BusCommand
cursorSetCmd = CursorSetCommand <$> busRootOpt <*> nameArg <*> idArg
  where
    idArg = argument auto (metavar "ID" <> help "Cursor value (next post id)")

cursorCmd :: Parser BusCommand
cursorCmd =
  subparser
    ( command "get" (info (cursorGetCmd <**> helper) (progDesc "Print current cursor"))
        <> command "set" (info (cursorSetCmd <**> helper) (progDesc "Set cursor"))
    )

statusCmd :: Parser BusCommand
statusCmd = StatusCommand <$> busRootOpt <*> depthOpt (Depth 1)

busParser :: Parser BusCommand
busParser =
  subparser
    ( command "new" (info (newCmd <**> helper) (progDesc "Start a bus: create ROOT, an empty log, and post 0 — the naming post — from --post or stdin"))
        <> command "post" (info (postCmd <**> helper) (progDesc "Post flags or JSON; --edge carries reply ancestry; the content is --post or piped on stdin"))
        <> command "watch" (info (watchCmd <**> helper) (progDesc "Observe posts addressed to NAME(s) or --to NAME; legacy positional watch registers names, --read-only writes no state"))
        <> command "notify" (info (notifyCmd <**> helper) (progDesc "Acknowledge runner notifications after printing them as JSONL; default to new posts, or replay with --since ID"))
        <> command "read" (info (readCmd <**> helper) (progDesc "Read posts addressed to NAMEs, or a thread by id"))
        <> command "inbox" (info (inboxCmd <**> helper) (progDesc "Print unread posts; --mark-read advances the saved cursor state"))
        <> command "retire" (info (retireCmd <**> helper) (progDesc "Record retirement in the saved bus state without signalling a process"))
        <> command "cursor" (info (cursorCmd <**> helper) (progDesc "Read or write the saved cursor state"))
        <> command "status" (info (statusCmd <**> helper) (progDesc "Unified seat census: circle counts, directed unread, and last-post anchors"))
    )

-- ---------------------------------------------------------------------------
-- Main dispatch
-- ---------------------------------------------------------------------------

runBusCommand :: BusCommand -> IO ()
runBusCommand (NewCommand root author tos body) = runNew root author tos body
runBusCommand (PostCommand root mfrom mto mpost edgeIds) =
  runPost root mfrom mto mpost edgeIds
runBusCommand (WatchCommand root spec) = runWatch root spec
runBusCommand (NotifyCommand root names since) = runNotify root names since
runBusCommand (ReadCommand root names since thr depth) = runRead root names since thr depth
runBusCommand (InboxCommand root name markRead depth) = runInbox root name markRead depth
runBusCommand (RetireCommand root name) = runRetire root name
runBusCommand (CursorGetCommand root name) = runCursorGet root name
runBusCommand (CursorSetCommand root name pid) = runCursorSet root name pid
runBusCommand (StatusCommand root depth) = runStatus root depth

-- | The refusal that keeps 'new' out of an existing history.
--
-- @new@ names a bus, and a name landing in the middle of someone else's log is
-- not a name. An empty log is accepted so a retried command still works.
newBusRefusal :: Int -> Maybe Text
newBusRefusal rows
  | rows <= 0 = Nothing
  | otherwise =
      Just
        ( "already a bus ("
            <> T.pack (show rows)
            <> " rows); new writes only an empty log"
        )

-- | Create a fresh root: the directory, an empty log, and post 0.
runNew :: FilePath -> Maybe Text -> [Text] -> Maybe Text -> IO ()
runNew root author topics contents0 = do
  root' <- resolveRoot root
  let logFile = root' </> "log.jsonl"
  exists <- doesFileExist logFile
  rows <- if exists then length <$> loadPosts logFile else pure 0
  forM_ (newBusRefusal rows) $ \why -> do
    TIO.hPutStrLn stderr ("🔴 " <> T.pack root' <> ": " <> why)
    exitFailure
  createDirectoryIfMissing True root'
  contents <- case contents0 of
    Just given -> pure given
    Nothing -> do
      tty <- isTerminal
      when tty (TIO.hPutStrLn stderr "post 0: ")
      TIO.getContents
  writeFile logFile ""
  stored <- postChecked root' (unStamped [fromMaybe "free-agent" author] topics [] contents)
  modifyState root' (registerNames (from (snd stored) <> to (snd stored)))
  TIO.putStrLn (encodeRow stored)

-- | Whether stdin is a terminal, which decides whether to prompt for post 0.
isTerminal :: IO Bool
isTerminal = hIsTerminalDevice stdin

-- ---------------------------------------------------------------------------
-- act: post
-- ---------------------------------------------------------------------------

-- | Resolve a bus root.
--
-- * An explicit @--root@ (anything but the default) is used unchanged.
-- * The default is the current directory, which walks up to the nearest
--   ancestor holding @log.jsonl@, so a bare @bus status@ in or below a board
--   directory needs no flags.
-- * The historical @FREE_AGENT_BUS_ROOT@ override still applies to the old
--   literal default @bus/@ and, so the crew's bare-invocation recipes keep
--   working through the alias, to the new cwd default as well.
resolveRoot :: FilePath -> IO FilePath
resolveRoot root = do
  envRoot <- lookupEnv "FREE_AGENT_BUS_ROOT"
  case envRoot of
    Just r | root == "bus/" || root == "." -> pure r
    _
      | root == "." -> walkUpToLog =<< getCurrentDirectory
      | otherwise -> pure root

-- | Walk up from a directory to the nearest ancestor holding @log.jsonl@.
-- When no board is found anywhere up the tree the starting directory is
-- returned, so the caller's @requireBus@ refusal names the directory the user
-- actually started from rather than the filesystem root.
walkUpToLog :: FilePath -> IO FilePath
walkUpToLog start = go start
  where
    go dir = do
      here <- doesFileExist (dir </> "log.jsonl")
      if here
        then pure dir
        else do
          let parent = takeDirectory dir
          if parent == dir then pure start else go parent

-- | Post to a root, refusing loudly when there is no bus there.
postChecked :: FilePath -> OBusPost -> IO BPost'
postChecked root p = do
  requireBus root
  committed <- loadLog root
  snd <$> runK (step (commitPost root)) (committed, p)

-- | The one wrong-root refusal: a root with no @log.jsonl@ is not a bus.
noBusMessage :: FilePath -> Text
noBusMessage root =
  "🔴 "
    <> T.pack root
    <> " — no log.jsonl; not a bus. Set FREE_AGENT_BUS_ROOT or use --root."

-- | Refuse loudly, and exit non-zero, unless ROOT holds a bus log.
requireBus :: FilePath -> IO ()
requireBus root = do
  exists <- doesFileExist (root </> "log.jsonl")
  unless exists $ do
    TIO.putStrLn (noBusMessage root)
    exitFailure

loadState :: FilePath -> IO BusState
loadState root =
  loadBusState root >>= either (\why -> TIO.hPutStrLn stderr ("🔴 " <> why) >> exitFailure) pure

modifyState :: FilePath -> (BusState -> BusState) -> IO ()
modifyState root transition =
  modifyBusState root transition >>= either (\why -> TIO.hPutStrLn stderr ("🔴 " <> why) >> exitFailure) pure

-- | One command on the act path: content as an option or on stdin, sender and
-- recipients defaulted, edges optional.
runPost :: FilePath -> Maybe Text -> [Text] -> Maybe Text -> [Int] -> IO ()
runPost root mfrom mto mpost edgeIds = do
  root' <- resolveRoot root
  built <- case mfrom of
    Just fromName -> do
      postText <- case mpost of
        Just content -> pure content
        Nothing -> do
          tty <- hIsTerminalDevice stdin
          if tty
            then do
              TIO.hPutStrLn stderr "🔴 post: nothing to post — pass --post TEXT or pipe the post content on stdin"
              exitFailure
            else TIO.getContents
      pure (unStamped [fromName] mto [] postText)
    Nothing -> case mpost of
      Just _ -> do
        TIO.putStrLn "🔴 post requires either --from (with --post or piped content) or JSON on stdin"
        exitFailure
      Nothing -> do
        line <- TIO.getLine
        case decodeJson (TE.encodeUtf8 line) of
          Left why -> invalidJson (T.pack why)
          Right json -> case decodeOPost json of
            Left why -> invalidJson why
            Right open -> pure open
  forM_ edgeIds $ \eid -> do
    verdict <- checkEdgeId root' eid
    case verdict of
      Left why -> do
        TIO.hPutStrLn stderr ("🔴 post: " <> why)
        exitFailure
      Right () -> pure ()
  stored <- postChecked root' (applyEdgeFlag edgeIds built)
  modifyState root' (registerNames (from (snd stored) ++ to (snd stored)))
  TIO.putStrLn (encodeRow stored)
  where
    invalidJson why = do
      TIO.putStrLn ("🔴 invalid post JSON: " <> why)
      exitFailure

-- ---------------------------------------------------------------------------
-- watch
-- ---------------------------------------------------------------------------

runWatch :: FilePath -> WatchSpec -> IO ()
runWatch root spec = do
  root' <- resolveRoot root
  when (watchReadOnly spec) $ requireBus root'
  let audience = nub (watchNames spec ++ watchTo spec)
      authors = watchFrom spec
      accepted stored
        | null authors = True
        | otherwise = any (`elem` authors) (from (snd stored))
      selectBatch batch
        | null authors = batch
        | otherwise = filter accepted batch
  when (null audience) $ do
    TIO.putStrLn "🔴 watch requires at least one name"
    exitFailure
  unless (watchReadOnly spec) $ modifyState root' (registerNames audience)
  committed <- loadLog root'
  let start = fromMaybe (nextStamp (stamperGraph committed)) (watchSince spec)
      watchAgent =
        Channel
          (K (\((_, current), batch) -> pure (selectBatch batch, current)))
          ( K $ \(batch, current) -> do
              forM_ batch $ \stored -> do
                TIO.putStrLn (encodeRow stored)
                hFlush stdout
              pure ((batch, current), Continue)
          )
  _ <- tailLog root' audience start watchAgent ([], committed)
  pure ()

-- | Print runner notifications and acknowledge each only after stdout accepts
-- the complete row. This is the stdout adapter; harness adapters use the same
-- 'runRunnerTail' callback boundary.
runNotify :: FilePath -> [Text] -> Maybe Int -> IO ()
runNotify root names since = do
  root' <- resolveRoot root
  requireBus root'
  when (null names) $ do
    TIO.putStrLn "🔴 notify requires at least one name"
    exitFailure
  committed <- loadLog root'
  let start = maybe RunnerTip ReplayFrom since
      callback (RunnerNotification entry) = do
        TIO.putStrLn (encodeRow entry)
        hFlush stdout
        pure (CallbackAccepted Continue)
  final <- runRunnerTail root' names start committed callback
  case runnerStop final of
    Just (RunnerFailed why) -> do
      TIO.hPutStrLn stderr ("🔴 bus notify callback failed at cursor " <> T.pack (show (runnerCursor final)) <> ": " <> why)
      exitFailure
    Just (RunnerInterrupted why) -> do
      TIO.hPutStrLn stderr ("⚠ bus notify interrupted at cursor " <> T.pack (show (runnerCursor final)) <> ": " <> why)
      exitFailure
    _ -> pure ()

-- | Strictly decode the complete log. A malformed row is an error, never an
-- empty view; the diagnostic carries its 1-based row and 0-based character
-- offset.
loadPosts :: FilePath -> IO [BPost']
loadPosts = readLogStrict

-- | Read a thread (all posts sharing a root id with the given post), or
-- posts addressed to NAMEs. A thread view ignores NAMEs. A path that is not
-- a bus is refused like every other command refuses it.
runRead :: FilePath -> [Text] -> Maybe Since -> Maybe Int -> Depth -> IO ()
runRead root names since mThread depth = do
  root' <- resolveRoot root
  requireBus root'
  committed <- loadLog root'
  case mThread of
    Just tid -> runThreadView (stamperPosts committed) tid depth
    Nothing -> do
      when (null names) $ do
        TIO.putStrLn "🔴 read requires NAME(s) or --edge ID"
        exitFailure
      sinceId <- case since of
        Nothing -> pure 0
        Just (SinceId pid) -> pure pid
        Just (SinceCursor name) -> readCursorAll <$> loadState root' <*> pure name
      traverse_ (TIO.putStrLn . renderWirePost depth) (readSince committed names sinceId)

-- | Print NAME's unread mail from the loaded cursor state. With
-- @--mark-read@, advance NAME's cursor in the latest locked snapshot.
runInbox :: FilePath -> Text -> Bool -> Depth -> IO ()
runInbox root name markRead depth = do
  root' <- resolveRoot root
  requireBus root'
  committed <- loadLog root'
  state <- loadState root'
  let sinceId = readCursorAll state name
      shown = readSince committed [name] sinceId
  traverse_ (TIO.putStrLn . renderWirePost depth) shown
  when (markRead && not (null shown)) $
    modifyState root' (writeCursor name (highestId shown + 1))

-- | The highest id in a non-empty set of stored posts.
highestId :: [BPost'] -> Int
highestId = maximum . mapMaybe (node . snd)

-- | Record retirement independently of process liveness in this command's
-- state. No process is signalled.
runRetire :: FilePath -> Text -> IO ()
runRetire root name = do
  root' <- resolveRoot root
  requireBus root'
  modifyState root' (writeRetirement name)
  TIO.putStrLn ("⚫ " <> name <> " retired on " <> T.pack root')

data ThreadRoot = ResolvedRoot (Maybe Int) | UnresolvedParent (Maybe Int)
  deriving (Eq, Ord)

-- | Group posts by the existing least-resolved-parent thread rule.
threadComponents :: [BPost'] -> [[BPost']]
threadComponents posts = Map.elems groups
  where
    frameId = node . snd
    rows = Map.fromListWith (flip (++)) [(frameId p, [p]) | p <- posts]
    uniqueParent pid = case Map.lookup pid rows of
      Just [p] -> Just p
      _ -> Nothing
    rootOf = go []
      where
        go seen p
          | p `elem` seen =
              ResolvedRoot (minimum (frameId p : map frameId (takeWhile (/= p) seen)))
          | otherwise = case edge (snd p) of
              [] -> ResolvedRoot (frameId p)
              citations -> case [parent | cited <- citations, Just parent <- [uniqueParent (Just cited)]] of
                [] -> UnresolvedParent (Just (minimum citations))
                parents -> go (p : seen) (minimumBy (comparing frameId) parents)
    groups = Map.fromListWith (++) [(rootOf p, [p]) | p <- posts]

-- | Print the group selected by the least-resolved-parent thread rule.
runThreadView :: [BPost'] -> Int -> Depth -> IO ()
runThreadView posts tid depth =
  case [vs | vs <- threadComponents posts, any ((== Just tid) . node . snd) vs] of
    (vs : _) -> traverse_ (TIO.putStrLn . renderWirePost depth) (sortOn (node . snd) vs)
    [] -> do
      TIO.putStrLn ("🔴 no post with id " <> T.pack (show tid))
      exitFailure

-- | Render a stored post at a cascade depth: the route, the line, the
-- verbatim frame.
renderWirePost :: Depth -> BPost' -> Text
renderWirePost = renderWirePostWith (const "")

-- | 'renderWirePost' with a per-name label appended to the names of the head
-- line. The label is evidence for a reader — this name is a person, not a
-- seat — and it never reaches depth 2, which is the log's own frame.
--
-- The label annotates names the row already carries; it adds, removes and
-- reorders nothing, so a view's rows are the same rows with or without it.
renderWirePostWith :: (Text -> Text) -> Depth -> BPost' -> Text
renderWirePostWith label (Depth d) stored
  | d <= 0 = headLine
  | d == 1 = headLine <> " " <> excerpt
  | otherwise = encodeRow stored
  where
    p = wirePost stored
    headLine = pid <> " " <> T.intercalate "," (map mark (from p)) <> "→" <> route
    pid = maybe "?" (T.pack . show) (node (snd stored))
    route = case to p of
      [] -> "public"
      ns -> T.intercalate "," (map mark ns)
    mark n = n <> label n
    excerpt = T.take 72 (T.takeWhile (/= '\n') (T.strip (post p)))

-- ---------------------------------------------------------------------------
-- cursor
-- ---------------------------------------------------------------------------

runCursorGet :: FilePath -> Text -> IO ()
runCursorGet root name = do
  root' <- resolveRoot root
  requireBus root'
  state <- loadState root'
  posts <- loadPosts (root' </> "log.jsonl")
  let tip = if null posts then 0 else highestId posts + 1
  TIO.putStrLn (T.pack (show (readCursor tip state name)))

runCursorSet :: FilePath -> Text -> Int -> IO ()
runCursorSet root name pid = do
  root' <- resolveRoot root
  requireBus root'
  modifyState root' (writeCursor name pid)

-- ---------------------------------------------------------------------------
-- status
-- ---------------------------------------------------------------------------

data SeatCircle = CircleLive | CircleCrashed | CircleRetired | CircleNonFab
  deriving (Eq, Ord, Show, Enum, Bounded)

circleGlyph :: SeatCircle -> Text
circleGlyph = \case
  CircleLive -> "🟣"
  CircleCrashed -> "🔴"
  CircleRetired -> "⚫"
  CircleNonFab -> "⚪"

-- | Classify fresh process evidence, with explicit retirement taking
-- precedence. White means non-fab: no usable pid or an inconclusive probe.
seatCircle :: Bool -> Maybe Heartbeat -> SeatCircle
seatCircle retired _ | retired = CircleRetired
seatCircle _ Nothing = CircleNonFab
seatCircle _ (Just (Heartbeat _ alive)) = case alive of
  Just True -> CircleLive
  Just False -> CircleCrashed
  Nothing -> CircleNonFab

data StatusRow = StatusRow
  { statusName :: Text,
    statusCircle :: SeatCircle,
    statusUnread :: Int,
    statusCursor :: Maybe Int,
    statusHeartbeat :: Maybe Heartbeat,
    statusRetired :: Bool,
    statusLast :: Maybe BPost'
  }

data StatusSnapshot = StatusSnapshot
  { snapshotLast :: Maybe BPost',
    snapshotRows :: [StatusRow]
  }

-- | Read the one status model: circle membership, directed unread mail, and
-- last posts. A missing cursor has the same meaning as in 'runInbox': every
-- addressed post is unread. Reading status never advances a cursor or writes
-- a heartbeat.
readStatus :: FilePath -> BusState -> IO StatusSnapshot
readStatus root state = do
  requireBus root
  posts <- loadPosts (root </> "log.jsonl")
  let stateNames =
        Map.keys (busPids state)
          ++ Set.toList (busRetirements state)
          ++ Map.keys (busCursors state)
          ++ Map.keys (busAgents state)
  rows <- traverse (statusRow posts) ((Set.toList . Set.fromList) (stateNames ++ participants posts))
  pure
    StatusSnapshot
      { snapshotLast = listToMaybe (sortOn (Down . node . snd) posts),
        snapshotRows = rows
      }
  where
    statusRow posts n = do
      let mcursor = readCursorMaybe state n
          retired = readRetirement state n
      mhb <- readHeartbeat state n
      let mailCursor = fromMaybe 0 mcursor
          unread = length [() | s <- posts, maybe False (>= mailCursor) (node (snd s)), deliversTo (snd s) [n]]
      pure
        StatusRow
          { statusName = n,
            statusCircle = seatCircle retired mhb,
            statusUnread = unread,
            statusCursor = mcursor,
            statusHeartbeat = mhb,
            statusRetired = retired,
            statusLast = lastFor n posts
          }

    lastFor n posts =
      listToMaybe $
        sortOn (Down . node . snd) $
          [s | s <- posts, n `elem` from (wirePost s) || n `elem` to (wirePost s)]

    participants posts =
      (Set.toList . Set.fromList)
        ( concatMap (from . wirePost) posts
            ++ concatMap (to . wirePost) posts
        )

renderStatus :: Depth -> StatusSnapshot -> Text
renderStatus (Depth d) snapshot =
  T.intercalate "\n" (statusHeader (snapshotLast snapshot) rows : body) <> "\n"
  where
    rows = snapshotRows snapshot
    body
      | d <= 0 = []
      | otherwise = concatMap (renderStatusRow d) rows

statusHeader :: Maybe BPost' -> [StatusRow] -> Text
statusHeader mlast rows =
  T.intercalate " " (counts <> ["| " <> lastText])
  where
    counts =
      [ circleGlyph c <> " " <> T.pack (show (length members))
      | c <- [minBound .. maxBound],
        let members = filter ((== c) . statusCircle) rows,
        not (null members)
      ]
    lastText = case mlast of
      Nothing -> "last —"
      Just s -> "last [#" <> maybe "?" (T.pack . show) (node (snd s)) <> "]"

renderStatusRow :: Int -> StatusRow -> [Text]
renderStatusRow d row =
  (circleGlyph (statusCircle row) <> " " <> statusLine row) : (if d >= 2 then statusEvidence row else [])

statusLine :: StatusRow -> Text
statusLine row =
  statusName row
    <> " ("
    <> T.pack (show (statusUnread row))
    <> ") "
    <> maybe "no posts" (\s -> "post [#" <> maybe "?" (T.pack . show) (node (snd s)) <> "]") (statusLast row)

statusEvidence :: StatusRow -> [Text]
statusEvidence row =
  maybe [] heartbeatEvidence (statusHeartbeat row)
    <> ["    retired: yes" | statusRetired row]
    <> ["    cursor: " <> maybe "—" (T.pack . show) (statusCursor row)]
    <> maybe [] (\s -> ["    log: " <> encodeRow s]) (statusLast row)
  where
    heartbeatEvidence (Heartbeat pid alive) =
      ["    pid: " <> T.pack (show pid) <> " " <> liveness]
      where
        liveness = case alive of
          Just True -> "live"
          Just False -> "gone"
          Nothing -> "unknown"

-- | Print the unified status snapshot. Depth 0 is the census, depth 1 adds
-- seat rows, and depth 2 adds the pid, retirement, cursor, and last-post evidence.
runStatus :: FilePath -> Depth -> IO ()
runStatus root depth = do
  root' <- resolveRoot root
  state <- loadState root'
  snapshot <- readStatus root' state
  TIO.putStr (renderStatus depth snapshot)
