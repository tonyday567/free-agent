{-# LANGUAGE OverloadedStrings #-}

-- | The @free-agent@ CLI: agent-instantiated seats.
--
-- Default command runs a Hermes-backed bus seat:
--
--   free-agent --root ROOT --name NAME
--
-- Other seat forms:
--
--   free-agent --backend kimi --root ROOT --name NAME
--   free-agent llm --root ROOT --name NAME
--   free-agent cmd --root ROOT --name NAME --cmd CMD [ARG...]
--   free-agent refresh --root ROOT --name NAME
--   free-agent stop --root ROOT
--
-- The board (log) verbs live in the @bus@ executable; @free-agent bus …@ is a
-- one-generation forwarding alias to it.
module Main (main) where

import Bus.Cli (depthOpt)
import Bus.Log (BusPost, OBusPost)
import Bus.State (BoardState, checkpointBoardState, loadBoardState)
import Circuit.Category (K (..))
import Circuit.Channel (Channel (..), Step (..))
import Control.Exception (IOException, try)
import Control.Monad (forM_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Version (showVersion)
import FreeAgent.Backend (Backend, BareConfig (..), acpBackend, commandBackend, defaultBareConfig, directHttpBackend, dshAcpBackendWith, dshBackend, gatewayBackend, hermesBackend, kimiBackend)
import FreeAgent.Backend.Acp (AcpConfig (..), AcpSelection (..), defaultAcpConfig)
import FreeAgent.Backend.Gateway (GatewayConfig (..), defaultGatewayConfig)
import FreeAgent.Backend.Usage (readDshSessionUsage, readHermesUsage, readUsageIdentity, renderUsageIdentity)
import FreeAgent.Cli.Bus (Depth (..), busForward, runRetire, runStatus)
import FreeAgent.Cli.Config
  ( AcpCliConfig (..),
    BackendConfig (..),
    BackendTag (..),
    CommandConfig (..),
    DshAcpConfig (..),
    DshConfig (..),
    GatewayCliConfig (..),
    HermesConfig (..),
    KimiConfig (..),
    LlmConfig (..),
    defaultBackendTag,
    parseAcpConfig,
    parseCommandConfig,
    parseDshAcpConfig,
    parseDshConfig,
    parseHermesConfig,
    parseLlmConfig,
    resolveBusRoot,
    resolveSeatRoots,
    rootOpt,
    swallowedSeatOption,
  )
import FreeAgent.Cli.Stop (StopReport (..), resumeBus, stopBus)
import FreeAgent.Protocol.Conversion (busConversion, hermesPrompt, kimiPrompt)
import FreeAgent.Protocol.Runtime
  ( AfterTurn (..),
    RebootConfig (..),
    RuntimeAgents (..),
    RuntimeError,
    RuntimeEvent (..),
    Seat (..),
    SeatAgent,
    renderRuntimeError,
    runRefreshedSeat,
    runRefreshedSeatWithMeter,
    runSeat,
  )
import FreeAgent.SeatState (SeatState, loadSeatState)
import Options.Applicative
import Paths_free_agent (version)
import System.Directory (createDirectoryIfMissing, getHomeDirectory, makeAbsolute)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure, exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (hSetEncoding, stderr, stdout, utf8)
import System.Posix.Process (createProcessGroupFor)
import System.Process (createProcess, proc, waitForProcess)

-- ---------------------------------------------------------------------------
-- Top-level command type
-- ---------------------------------------------------------------------------

data Command
  = AgentCmd BackendConfig
  | UsageCmd HermesUsageSource
  | RefreshCmd HermesConfig
  | StopCmd FilePath (Maybe Text) Bool
  | RetireCmd FilePath Text
  | StatusCmd FilePath Depth
  | BusForwardCmd
  deriving (Show)

data HermesUsageSource
  = HermesSessionFile FilePath
  | HermesUsageFile FilePath
  deriving (Show)

-- ---------------------------------------------------------------------------
-- Backend tag for default agent command
-- ---------------------------------------------------------------------------

backendFlag :: Parser BackendTag
backendFlag =
  option
    (eitherReader parseTag)
    ( long "backend"
        <> short 'b'
        <> metavar "BACKEND"
        <> value defaultBackendTag
        <> showDefault
        <> help "Agent backend for the default seat: hermes | kimi | gateway"
    )
  where
    parseTag "hermes" = Right HermesTag
    parseTag "kimi" = Right KimiTag
    parseTag "gateway" = Right GatewayTag
    parseTag other = Left ("unknown backend: " ++ other)

toKimiConfig :: HermesConfig -> KimiConfig
toKimiConfig h =
  KimiConfig
    { kcRoot = hcRoot h,
      kcNames = hcNames h,
      kcSessionFile = hcSessionFile h,
      kcModel = hcModel h,
      kcProvider = hcProvider h
    }

toGatewayConfig :: HermesConfig -> GatewayCliConfig
toGatewayConfig h =
  GatewayCliConfig
    { gcwRoot = hcRoot h,
      gcwNames = hcNames h,
      gcwBaseUrl = gwBaseUrl defaultGatewayConfig,
      gcwKeyEnv = gwKeyEnv defaultGatewayConfig
    }

defaultAgentParser :: Parser Command
defaultAgentParser =
  AgentCmd
    <$> (mkBackend <$> backendFlag <*> parseHermesConfig)
  where
    mkBackend HermesTag cfg = BackendHermes cfg
    mkBackend KimiTag cfg = BackendKimi (toKimiConfig cfg)
    mkBackend GatewayTag cfg = BackendGateway (toGatewayConfig cfg)

-- ---------------------------------------------------------------------------
-- Top-level parser
-- ---------------------------------------------------------------------------

commandParser :: Parser Command
commandParser =
  subparser
    ( command "bus" (info (pure BusForwardCmd <**> helper) (progDesc "Forward to the bus executable (deprecated alias)"))
        <> command "llm" (info (AgentCmd . BackendLlm <$> parseLlmConfig <**> helper) (progDesc "Direct API seat"))
        <> command "cmd" (info (AgentCmd . BackendCommand <$> parseCommandConfig <**> helper) (progDesc "External-command seat"))
        <> command "dsh" (info (AgentCmd . BackendDsh <$> parseDshConfig <**> helper) (progDesc "DSH seat"))
        <> command "dsh-acp" (info (AgentCmd . BackendDshAcp <$> parseDshAcpConfig <**> helper) (progDesc "Persistent DSH ACP seat"))
        <> command "acp" (info (AgentCmd . BackendAcp <$> parseAcpConfig <**> helper) (progDesc "ACP seat (persistent repl)"))
        <> command
          "usage"
          ( info
              ( subparser
                  ( command
                      "hermes"
                      (info (UsageCmd <$> hermesUsageSourceParser <**> helper) (progDesc "Latest-prompt tokens or one-shot C/F/O identity for Hermes"))
                  )
                  <**> helper
              )
              (progDesc "Seat usage measurements")
          )
        <> command
          "refresh"
          ( info
              (RefreshCmd <$> parseHermesConfig <**> helper)
              (progDesc "Run a Hermes seat with SeatState refresh policy")
          )
        <> command
          "retire"
          ( info
              (RetireCmd <$> rootOpt <*> argument (T.pack <$> str) (metavar "NAME") <**> helper)
              (progDesc "Retire a seat in FREE_AGENT_PATH without signalling its process")
          )
        <> command
          "status"
          ( info
              (StatusCmd <$> rootOpt <*> depthOpt (Depth 1) <**> helper)
              (progDesc "Seat census from FREE_AGENT_PATH with mail evidence from BUS_PATH")
          )
        <> command
          "stop"
          ( info
              ( StopCmd
                  <$> rootOpt
                  <*> optional
                    ( option
                        (T.pack <$> str)
                        (long "name" <> short 'n' <> metavar "NAME" <> help "Stop only this seat (default: every live seat)")
                    )
                  <*> switch (long "resume" <> help "Clear the stop marker instead of stopping")
                    <**> helper
              )
              (progDesc "Big red button: stop live seats and block relaunch until --resume")
          )
    )
    <|> defaultAgentParser

hermesUsageSourceParser :: Parser HermesUsageSource
hermesUsageSourceParser =
  (HermesSessionFile <$> argument str (metavar "SESSION_FILE"))
    <|> ( HermesUsageFile
            <$> strOption
              ( long "usage-file"
                  <> metavar "PATH"
                  <> help "Read C/F/O from Hermes -z --usage-file; context history is reported unavailable"
              )
        )

opts :: ParserInfo Command
opts =
  info
    ((commandParser <**> helper) <**> versionOption)
    ( fullDesc
        <> progDesc "Agent-instantiated seats: run, refresh, stop, and usage"
        <> header "free-agent - the seat runtime (bus verbs live in `bus`)"
        <> footer "Post content is plain text: recipients are the --to names, ancestry is --edge."
    )

versionOption :: Parser (a -> a)
versionOption =
  infoOption
    ("free-agent " <> showVersion version)
    ( long "version"
        <> short 'V'
        <> help "Print the build version and exit"
    )

-- ---------------------------------------------------------------------------
-- Main dispatch
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  -- A cold ssh often lands with an ASCII locale, and every glyph this tool
  -- prints (🔴, 🟣, ⟜) is then an encoding error rather than output. The wire
  -- is UTF-8, so the handles say so regardless of what the shell inherited.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  argv <- getArgs
  case busForward argv of
    Just rest -> forwardToBus rest
    Nothing -> execParser opts >>= dispatch

-- | The one-generation deprecation alias: @free-agent bus …@ runs the
-- standalone @bus@ executable instead, with one deprecation line on stderr
-- and the caller's stdio, environment and working directory inherited.
forwardToBus :: [String] -> IO a
forwardToBus rest = do
  TIO.hPutStrLn stderr "⚠ free-agent bus is deprecated — forwarding to the bus executable (one generation)"
  (_, _, _, ph) <- createProcess (proc "bus" rest)
  code <- waitForProcess ph
  exitWith code

dispatch :: Command -> IO ()
dispatch = \case
  AgentCmd backend -> seatMain (runBackend backend)
  BusForwardCmd -> forwardToBus [] -- unreachable: the alias is intercepted in main
  UsageCmd source -> case source of
    HermesSessionFile sessionFile ->
      readHermesUsage sessionFile >>= \case
        Left err -> TIO.putStrLn ("🔴 " <> err) >> exitFailure
        Right (sid, tokens) -> TIO.putStrLn ("🟢 session=" <> sid <> " prompt_tokens=" <> T.pack (show tokens))
    HermesUsageFile usageFile ->
      readUsageIdentity usageFile >>= \case
        Left err -> TIO.putStrLn ("🔴 " <> err) >> exitFailure
        Right identity -> TIO.putStr (renderUsageIdentity identity)
  RefreshCmd cfg -> seatMain (runHermesRefresh cfg)
  RetireCmd root name -> runRetire root name
  StatusCmd root depth -> runStatus root depth
  StopCmd root mname resumeFlag
    | resumeFlag -> do
        boardRoot <- resolveBusRoot root
        result <- resumeBus boardRoot
        case result of
          Left err -> TIO.hPutStrLn stderr ("🔴 " <> err) >> exitFailure
          Right () -> TIO.putStrLn ("🟢 " <> T.pack boardRoot <> " resumed")
    | otherwise -> do
        (boardRoot, seatRoot) <- resolveSeatRoots root
        result <- stopBus boardRoot seatRoot mname
        case result of
          Left err -> TIO.hPutStrLn stderr ("🔴 " <> err) >> exitFailure
          Right report -> do
            TIO.putStrLn $
              "🔴 stopped "
                <> T.intercalate "," (stoppedSeats report)
                <> "; marker "
                <> T.pack (stopMarker report)
                <> (if null (cancelledPosts report) then "" else "; cancelled posts " <> T.intercalate "," (map (T.pack . show) (cancelledPosts report)))

-- | A seat runs its backend children in the seat's own process group, so the
-- red stop button can TERM/KILL the whole tree together.
seatMain :: IO () -> IO ()
seatMain run = do
  _ <- try @IOException (createProcessGroupFor 0)
  run

runBackend :: BackendConfig -> IO ()
runBackend (BackendHermes cfg) = runHermes cfg
runBackend (BackendKimi cfg) = runKimi cfg
runBackend (BackendDsh cfg) = runDsh cfg
runBackend (BackendDshAcp cfg) = runDshAcp cfg
runBackend (BackendAcp cfg) = runAcp cfg
runBackend (BackendLlm cfg) = runLlm cfg
runBackend (BackendCommand cfg) = runCommand cfg
runBackend (BackendGateway cfg) = runGateway cfg

-- ---------------------------------------------------------------------------
-- Shared seat configuration
-- ---------------------------------------------------------------------------

cliRuntimeAgents :: FilePath -> Seat -> RuntimeAgents
cliRuntimeAgents root seat =
  RuntimeAgents
    { runtimeCheckpoint = Step (K (\((), bus) -> ((),) <$> checkpointBoardState root (seatName seat) bus)),
      runtimeReport =
        Channel
          ( K $ \((), event) -> case event of
              RuntimeInfo line -> TIO.putStrLn line
              RuntimeWarning line -> TIO.hPutStrLn stderr line
          )
          (K (\() -> pure ((), ())))
    }

runCliSeat :: FilePath -> Seat -> Backend -> SeatAgent -> IO ()
runCliSeat root seat backend agent = do
  loaded <- loadRuntimeState root (seatAgentRoot seat)
  runSeat (cliRuntimeAgents root seat) loaded seat backend agent >>= finishRuntime

runCliRefreshedSeat :: FilePath -> RebootConfig -> Seat -> Backend -> SeatAgent -> IO ()
runCliRefreshedSeat root rebootConfig seat backend agent = do
  loaded <- loadRuntimeState root (seatAgentRoot seat)
  runRefreshedSeat (cliRuntimeAgents root seat) loaded rebootConfig seat backend agent >>= finishRuntime

runCliRefreshedSeatWith :: IO (Either Text Int) -> FilePath -> RebootConfig -> Seat -> Backend -> SeatAgent -> IO ()
runCliRefreshedSeatWith meter root rebootConfig seat backend agent = do
  loaded <- loadRuntimeState root (seatAgentRoot seat)
  runRefreshedSeatWithMeter meter (cliRuntimeAgents root seat) loaded rebootConfig seat backend agent >>= finishRuntime

loadRuntimeState :: FilePath -> FilePath -> IO (Either Text (BoardState, SeatState))
loadRuntimeState boardRoot seatRoot = do
  board <- loadBoardState boardRoot
  seats <- loadSeatState seatRoot
  pure ((,) <$> board <*> seats)

finishRuntime :: Either RuntimeError () -> IO ()
finishRuntime = \case
  Right () -> pure ()
  Left err -> TIO.hPutStrLn stderr ("🔴 " <> renderRuntimeError err) >> exitFailure

agentNameOf :: [Text] -> Text
agentNameOf [] = "agent"
agentNameOf (n : _) = n

defaultSessionFile :: FilePath -> [Text] -> FilePath
defaultSessionFile root names = root </> ".sessions" </> T.unpack (agentNameOf names) <> ".sid"

mailCommit :: Text -> K IO ((), [BusPost]) Text
mailCommit agentName = K (pure . commit (busConversion agentName []))

carryOnEmit :: K IO () (AfterTurn, [OBusPost])
carryOnEmit = K (const (pure (CarryOn, [])))

runHermes :: HermesConfig -> IO ()
runHermes = runHermesRefresh

runHermesRefresh :: HermesConfig -> IO ()
runHermesRefresh cfg = do
  (seat, backend, agent, sessionFile) <- hermesSeat cfg
  runCliRefreshedSeat (seatRoot seat) (RebootConfig sessionFile) seat backend agent

hermesSeat :: HermesConfig -> IO (Seat, Backend, SeatAgent, FilePath)
hermesSeat cfg = do
  (boardRoot, agentRoot) <- resolveSeatRoots (hcRoot cfg)
  let names = hcNames cfg
      agentName = agentNameOf names
      sessionFile = fromMaybe (defaultSessionFile agentRoot names) (hcSessionFile cfg)
      backend = hermesBackend (hcModel cfg) (hcProvider cfg) (hcReasoning cfg) (hcYolo cfg) sessionFile
      promptFor ((), storedBatch) =
        pure (hermesPrompt agentName storedBatch)
  createDirectoryIfMissing True (takeDirectory sessionFile)
  TIO.putStrLn $ "   session: " <> T.pack sessionFile
  pure (Seat agentName names boardRoot agentRoot, backend, Channel (K promptFor) carryOnEmit, sessionFile)

runKimi :: KimiConfig -> IO ()
runKimi cfg = do
  (boardRoot, agentRoot) <- resolveSeatRoots (kcRoot cfg)
  let names = kcNames cfg
      agentName = agentNameOf names
      sessionFile = fromMaybe (defaultSessionFile agentRoot names) (kcSessionFile cfg)
      backend = kimiBackend (kcModel cfg) (kcProvider cfg) sessionFile
      promptFor ((), storedBatch) = pure (kimiPrompt storedBatch)
  createDirectoryIfMissing True (takeDirectory sessionFile)
  TIO.putStrLn $ "   session: " <> T.pack sessionFile
  runCliSeat boardRoot (Seat agentName names boardRoot agentRoot) backend (Channel (K promptFor) carryOnEmit)

runDsh :: DshConfig -> IO ()
runDsh cfg = do
  (boardRoot, agentRoot) <- resolveSeatRoots (dcRoot cfg)
  let names = dcNames cfg
      agentName = agentNameOf names
      sessionPath = agentRoot </> ".transcripts" </> T.unpack agentName <> ".sid"
      backend = dshBackend Nothing (dcDshPatch cfg) (dcDshModelPatch cfg) sessionPath
  createDirectoryIfMissing True (takeDirectory sessionPath)
  TIO.putStrLn $ "   patch: " <> T.pack (dcDshPatch cfg)
  forM_ (dcDshModelPatch cfg) $ \path ->
    TIO.putStrLn $ "   model patch: " <> T.pack path
  runCliSeat boardRoot (Seat agentName names boardRoot agentRoot) backend (Channel (mailCommit agentName) carryOnEmit)

runDshAcp :: DshAcpConfig -> IO ()
runDshAcp cfg = do
  (boardRoot, configuredAgentRoot) <- resolveSeatRoots (dacRoot cfg)
  root <- makeAbsolute boardRoot
  agentRoot <- makeAbsolute configuredAgentRoot
  workspace <- makeAbsolute (dacWorkspace cfg)
  dshHome <- makeAbsolute (dacDshHome cfg)
  basePatch <- makeAbsolute (dacDshPatch cfg)
  modelPatch <- traverse makeAbsolute (dacDshModelPatch cfg)
  let names = dacNames cfg
      agentName = agentNameOf names
      sessionPath = defaultSessionFile agentRoot names
      framedPrompt = "Your name on the free-agent bus is " <> agentName <> ".\n\n"
      selection = AcpSelection (dacProvider cfg) (dacModel cfg) (dacReasoning cfg)
      backend =
        dshAcpBackendWith
          selection
          (Just framedPrompt)
          basePatch
          modelPatch
          workspace
          dshHome
          sessionPath
      meter = fmap snd <$> readDshSessionUsage dshHome sessionPath
  createDirectoryIfMissing True workspace
  createDirectoryIfMissing True dshHome
  createDirectoryIfMissing True (takeDirectory sessionPath)
  TIO.putStrLn "   protocol: dsh acp"
  TIO.putStrLn $ "   workspace: " <> T.pack workspace
  TIO.putStrLn $ "   DSH_HOME: " <> T.pack dshHome
  TIO.putStrLn $ "   patch: " <> T.pack basePatch
  forM_ modelPatch $ \path ->
    TIO.putStrLn $ "   model patch: " <> T.pack path
  forM_ (dacProvider cfg) $ \provider ->
    TIO.putStrLn $ "   provider: " <> provider
  forM_ (dacModel cfg) $ \model ->
    TIO.putStrLn $ "   model: " <> model
  forM_ (dacReasoning cfg) $ \effort ->
    TIO.putStrLn $ "   reasoning: " <> effort
  runCliRefreshedSeatWith meter root (RebootConfig sessionPath) (Seat agentName names root agentRoot) backend (Channel (mailCommit agentName) carryOnEmit)

acpTurnMicros :: Int
acpTurnMicros = 600_000_000

runAcp :: AcpCliConfig -> IO ()
runAcp cfg = do
  (boardRoot, agentRoot) <- resolveSeatRoots (acRoot cfg)
  let names = acNames cfg
      agentName = agentNameOf names
      framedPrompt = "Your name on the free-agent bus is " <> agentName <> ".\n\n"
      backend =
        acpBackend
          defaultAcpConfig {acpCommand = acAcpCommand cfg, acpWorkDir = agentRoot}
          acpTurnMicros
          framedPrompt
  TIO.putStrLn $ "   protocol: acp (" <> T.pack (acAcpCommand cfg) <> ")"
  runCliSeat boardRoot (Seat agentName names boardRoot agentRoot) backend (Channel (mailCommit agentName) carryOnEmit)

runLlm :: LlmConfig -> IO ()
runLlm cfg = do
  key <- lookupEnv (lcKeyEnv cfg)
  case key of
    Nothing -> do
      TIO.hPutStrLn stderr ("🔴 " <> T.pack (lcKeyEnv cfg) <> " environment variable not set")
      exitFailure
    Just k -> do
      (boardRoot, agentRoot) <- resolveSeatRoots (lcRoot cfg)
      let names = lcNames cfg
          agentName = agentNameOf names
          bareCfg =
            defaultBareConfig
              { agentName = agentName,
                baseUrl = lcBaseUrl cfg,
                model = fromMaybe (model defaultBareConfig) (lcModel cfg),
                key = T.pack k
              }
          backend = directHttpBackend bareCfg ""
      TIO.putStrLn $ "   base: " <> baseUrl bareCfg
      TIO.putStrLn $ "   model: " <> model bareCfg
      runCliSeat boardRoot (Seat agentName names boardRoot agentRoot) backend (Channel (mailCommit agentName) carryOnEmit)

runGateway :: GatewayCliConfig -> IO ()
runGateway cfg = do
  (boardRoot, agentRoot) <- resolveSeatRoots (gcwRoot cfg)
  home <- getHomeDirectory
  let names = gcwNames cfg
      agentName = agentNameOf names
      framedPrompt = "Your name on the free-agent bus is " <> agentName <> ".\n\n"
      gwCfg = defaultGatewayConfig {gwBaseUrl = gcwBaseUrl cfg, gwKeyEnv = gcwKeyEnv cfg, gwCwd = home </> "pit"}
      backend = gatewayBackend gwCfg framedPrompt
  TIO.putStrLn $ "   gateway: " <> gwBaseUrl gwCfg
  runCliSeat boardRoot (Seat agentName names boardRoot agentRoot) backend (Channel (mailCommit agentName) carryOnEmit)

runCommand :: CommandConfig -> IO ()
runCommand cfg = do
  (boardRoot, agentRoot) <- resolveSeatRoots (ccRoot cfg)
  let names = ccNames cfg
      agentName = agentNameOf names
      backend = commandBackend (ccCmd cfg) (ccArgs cfg)
  TIO.putStrLn $ "   command: " <> T.pack (ccCmd cfg) <> " " <> T.intercalate " " (map T.pack (ccArgs cfg))
  case swallowedSeatOption (ccArgs cfg) of
    [] -> pure ()
    shadowed ->
      TIO.putStrLn $
        "⚠ "
          <> T.intercalate ", " (map T.pack shadowed)
          <> " came after `--`, so it is the command's argv and the seat never saw "
          <> (if length shadowed == 1 then "it." else "them.")
          <> " Put the seat's own flags before --cmd: `--root bus/ --cmd /bin/sh -- -c ...`"
  runCliSeat boardRoot (Seat agentName names boardRoot agentRoot) backend (Channel (mailCommit agentName) carryOnEmit)
