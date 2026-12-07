{-# LANGUAGE OverloadedStrings #-}

-- | Unified free-agent CLI.
--
-- Default command runs a Hermes-backed bus seat:
--
--   free-agent --root ROOT --name NAME
--
-- Other forms:
--
--   free-agent --backend kimi --root ROOT --name NAME
--   free-agent llm --root ROOT --name NAME
--   free-agent cmd --root ROOT --name NAME --cmd CMD [ARG...]
--   free-agent bus [SUBCOMMAND]
--   free-agent status [ROOT]
module Main (main) where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Circuit.Post (PendingPost, Post (..))
import Control.Monad (forM_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Version (showVersion)
import FreeAgent.Backend (Backend, BareConfig (..), acpBackend, commandBackend, defaultBareConfig, directHttpBackend, dshAcpBackend, dshBackend, gatewayBackend, hermesBackend, kimiBackend)
import FreeAgent.Backend.Acp (AcpConfig (..), defaultAcpConfig)
import FreeAgent.Backend.Gateway (GatewayConfig (..), defaultGatewayConfig)
import FreeAgent.Backend.Usage (readHermesUsage, readUsageIdentity, renderUsageIdentity)
import FreeAgent.Cli.Bus (BusCommand, Depth (..), busParser, depthOpt, runBusCommand, runStatus)
import FreeAgent.Cli.Config
  ( AcpCliConfig (..),
    BackendConfig (..),
    CommandConfig (..),
    DshAcpConfig (..),
    DshConfig (..),
    GatewayCliConfig (..),
    HermesConfig (..),
    KimiConfig (..),
    LlmConfig (..),
    parseAcpConfig,
    parseCommandConfig,
    parseDshAcpConfig,
    parseDshConfig,
    parseHermesConfig,
    parseLlmConfig,
    swallowedSeatOption,
  )
import FreeAgent.Protocol.BusSnapshot (loadBusState, saveBusState)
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
    runSeat,
  )
import Numeric.Natural (Natural)
import Options.Applicative
import Paths_free_agent (version)
import System.Directory (createDirectoryIfMissing, getHomeDirectory, makeAbsolute)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (stderr)

-- ---------------------------------------------------------------------------
-- Top-level command type
-- ---------------------------------------------------------------------------

data Command
  = AgentCmd BackendConfig
  | BusCmd BusCommand
  | StatusCmd FilePath Depth
  | UsageCmd HermesUsageSource
  | RefreshCmd HermesConfig
  deriving (Show)

data HermesUsageSource
  = HermesSessionFile FilePath
  | HermesUsageFile FilePath
  deriving (Show)

-- ---------------------------------------------------------------------------
-- Backend tag for default agent command
-- ---------------------------------------------------------------------------

data BackendTag = HermesTag | KimiTag | GatewayTag
  deriving (Show, Eq)

backendFlag :: Parser BackendTag
backendFlag =
  option
    (eitherReader parseTag)
    ( long "backend"
        <> short 'b'
        <> metavar "BACKEND"
        <> value HermesTag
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
    ( command "bus" (info (BusCmd <$> busParser <**> helper) (progDesc "Bus subcommands"))
        <> command "llm" (info (AgentCmd . BackendLlm <$> parseLlmConfig <**> helper) (progDesc "Direct API seat"))
        <> command "cmd" (info (AgentCmd . BackendCommand <$> parseCommandConfig <**> helper) (progDesc "External-command seat"))
        <> command "dsh" (info (AgentCmd . BackendDsh <$> parseDshConfig <**> helper) (progDesc "DSH seat"))
        <> command "dsh-acp" (info (AgentCmd . BackendDshAcp <$> parseDshAcpConfig <**> helper) (progDesc "Persistent DSH ACP seat"))
        <> command "acp" (info (AgentCmd . BackendAcp <$> parseAcpConfig <**> helper) (progDesc "ACP seat (persistent repl)"))
        <> command "status" (info (StatusCmd <$> rootOpt <*> depthOpt (Depth 1) <**> helper) (progDesc "Unified bus seat census"))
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
              (progDesc "Run a Hermes seat with BusState refresh policy")
          )
    )
    <|> defaultAgentParser
  where
    rootOpt =
      option
        str
        ( long "root"
            <> short 'r'
            <> metavar "ROOT"
            <> value "bus/"
            <> showDefault
            <> help "Bus root directory"
        )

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
        <> progDesc "Unified free-agent CLI"
        <> header "free-agent - bus, seats, and status"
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
  cmd <- execParser opts
  case cmd of
    AgentCmd backend -> runBackend backend
    BusCmd busCmd -> runBusCommand busCmd
    StatusCmd root depth -> runStatus root depth
    UsageCmd source -> case source of
      HermesSessionFile sessionFile ->
        readHermesUsage sessionFile >>= \case
          Left err -> TIO.putStrLn ("🔴 " <> err) >> exitFailure
          Right (sid, tokens) -> TIO.putStrLn ("🟢 session=" <> sid <> " prompt_tokens=" <> T.pack (show tokens))
      HermesUsageFile usageFile ->
        readUsageIdentity usageFile >>= \case
          Left err -> TIO.putStrLn ("🔴 " <> err) >> exitFailure
          Right identity -> TIO.putStr (renderUsageIdentity identity)
    RefreshCmd cfg -> runHermesRefresh cfg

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

cliRuntimeAgents :: FilePath -> RuntimeAgents
cliRuntimeAgents root =
  RuntimeAgents
    { runtimeCheckpoint =
        Channel
          (K (pure . fst))
          (K (\bus -> (bus,) <$> saveBusState root bus)),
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
  loaded <- loadBusState root
  runSeat (cliRuntimeAgents root) loaded seat backend agent >>= finishRuntime

runCliRefreshedSeat :: FilePath -> RebootConfig -> Seat -> Backend -> SeatAgent -> IO ()
runCliRefreshedSeat root rebootConfig seat backend agent = do
  loaded <- loadBusState root
  runRefreshedSeat (cliRuntimeAgents root) loaded rebootConfig seat backend agent >>= finishRuntime

finishRuntime :: Either RuntimeError () -> IO ()
finishRuntime = \case
  Right () -> pure ()
  Left err -> TIO.hPutStrLn stderr ("🔴 " <> renderRuntimeError err) >> exitFailure

agentNameOf :: [Text] -> Text
agentNameOf [] = "agent"
agentNameOf (n : _) = n

defaultSessionFile :: FilePath -> [Text] -> FilePath
defaultSessionFile root names = root </> ".sessions" </> T.unpack (agentNameOf names) <> ".sid"

decoratePost :: Post Natural [] Text Text -> Post Natural [] Text Text
decoratePost (Post identity authors routes edges content) =
  Post identity authors routes edges decorated
  where
    decorated = "[post " <> T.pack (show identity) <> "] " <> T.intercalate "," authors <> ": " <> content

renderMail :: [Post Natural [] Text Text] -> Text
renderMail = T.intercalate "\n\n" . map (post . decoratePost)

mailCommit :: K IO (Maybe Text, [Post Natural [] Text Text]) Text
mailCommit = K (pure . renderMail . snd)

carryOnEmit :: K IO () (AfterTurn, [PendingPost Natural [] Text Text])
carryOnEmit = K (const (pure (CarryOn, [])))

runHermes :: HermesConfig -> IO ()
runHermes = runHermesRefresh

runHermesRefresh :: HermesConfig -> IO ()
runHermesRefresh cfg = do
  (seat, backend, agent, sessionFile) <- hermesSeat cfg
  runCliRefreshedSeat (hcRoot cfg) (RebootConfig sessionFile) seat backend agent

hermesSeat :: HermesConfig -> IO (Seat, Backend, SeatAgent, FilePath)
hermesSeat cfg = do
  let names = hcNames cfg
      agentName = agentNameOf names
      root = hcRoot cfg
      sessionFile = fromMaybe (defaultSessionFile root names) (hcSessionFile cfg)
      framedPrompt = "Your name on the free-agent bus is " <> agentName <> ".\n\n"
      backend = hermesBackend (hcModel cfg) (hcProvider cfg) (hcReasoning cfg) (hcYolo cfg) sessionFile
      promptFor (handoff, storedBatch) =
        pure (framedPrompt <> fromMaybe "" handoff <> "\n\nUser messages:\n" <> renderMail storedBatch)
  createDirectoryIfMissing True (takeDirectory sessionFile)
  TIO.putStrLn $ "   session: " <> T.pack sessionFile
  pure (Seat agentName names root, backend, Channel (K promptFor) carryOnEmit, sessionFile)

runKimi :: KimiConfig -> IO ()
runKimi cfg = do
  let names = kcNames cfg
      agentName = agentNameOf names
      sessionFile = fromMaybe (defaultSessionFile (kcRoot cfg) names) (kcSessionFile cfg)
      backend = kimiBackend (kcModel cfg) (kcProvider cfg) sessionFile
      promptFor (_, storedBatch) = pure ("\n\nUser messages:\n" <> renderMail storedBatch)
  createDirectoryIfMissing True (takeDirectory sessionFile)
  TIO.putStrLn $ "   session: " <> T.pack sessionFile
  runCliSeat (kcRoot cfg) (Seat agentName names (kcRoot cfg)) backend (Channel (K promptFor) carryOnEmit)

runDsh :: DshConfig -> IO ()
runDsh cfg = do
  let names = dcNames cfg
      agentName = agentNameOf names
      sessionPath = dcRoot cfg </> ".transcripts" </> T.unpack agentName <> ".sid"
      backend = dshBackend Nothing (dcDshPatch cfg) (dcDshModelPatch cfg) sessionPath
  createDirectoryIfMissing True (takeDirectory sessionPath)
  TIO.putStrLn $ "   patch: " <> T.pack (dcDshPatch cfg)
  forM_ (dcDshModelPatch cfg) $ \path ->
    TIO.putStrLn $ "   model patch: " <> T.pack path
  runCliSeat (dcRoot cfg) (Seat agentName names (dcRoot cfg)) backend (Channel mailCommit carryOnEmit)

runDshAcp :: DshAcpConfig -> IO ()
runDshAcp cfg = do
  root <- makeAbsolute (dacRoot cfg)
  workspace <- makeAbsolute (dacWorkspace cfg)
  dshHome <- makeAbsolute (dacDshHome cfg)
  basePatch <- makeAbsolute (dacDshPatch cfg)
  modelPatch <- traverse makeAbsolute (dacDshModelPatch cfg)
  let names = dacNames cfg
      agentName = agentNameOf names
      sessionPath = defaultSessionFile root names
      framedPrompt = "Your name on the free-agent bus is " <> agentName <> ".\n\n"
      backend =
        dshAcpBackend
          (Just framedPrompt)
          basePatch
          modelPatch
          workspace
          dshHome
          sessionPath
  createDirectoryIfMissing True workspace
  createDirectoryIfMissing True dshHome
  createDirectoryIfMissing True (takeDirectory sessionPath)
  TIO.putStrLn "   protocol: dsh acp"
  TIO.putStrLn $ "   workspace: " <> T.pack workspace
  TIO.putStrLn $ "   DSH_HOME: " <> T.pack dshHome
  TIO.putStrLn $ "   patch: " <> T.pack basePatch
  forM_ modelPatch $ \path ->
    TIO.putStrLn $ "   model patch: " <> T.pack path
  runCliSeat root (Seat agentName names root) backend (Channel mailCommit carryOnEmit)

acpTurnMicros :: Int
acpTurnMicros = 600_000_000

runAcp :: AcpCliConfig -> IO ()
runAcp cfg = do
  let names = acNames cfg
      agentName = agentNameOf names
      framedPrompt = "Your name on the free-agent bus is " <> agentName <> ".\n\n"
      backend =
        acpBackend
          defaultAcpConfig {acpCommand = acAcpCommand cfg, acpWorkDir = acRoot cfg}
          acpTurnMicros
          framedPrompt
  TIO.putStrLn $ "   protocol: acp (" <> T.pack (acAcpCommand cfg) <> ")"
  runCliSeat (acRoot cfg) (Seat agentName names (acRoot cfg)) backend (Channel mailCommit carryOnEmit)

runLlm :: LlmConfig -> IO ()
runLlm cfg = do
  key <- lookupEnv (lcKeyEnv cfg)
  case key of
    Nothing -> do
      TIO.hPutStrLn stderr ("🔴 " <> T.pack (lcKeyEnv cfg) <> " environment variable not set")
      exitFailure
    Just k -> do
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
      runCliSeat (lcRoot cfg) (Seat agentName names (lcRoot cfg)) backend (Channel mailCommit carryOnEmit)

runGateway :: GatewayCliConfig -> IO ()
runGateway cfg = do
  home <- getHomeDirectory
  let names = gcwNames cfg
      agentName = agentNameOf names
      framedPrompt = "Your name on the free-agent bus is " <> agentName <> ".\n\n"
      gwCfg = defaultGatewayConfig {gwBaseUrl = gcwBaseUrl cfg, gwKeyEnv = gcwKeyEnv cfg, gwCwd = home </> "pit"}
      backend = gatewayBackend gwCfg framedPrompt
  TIO.putStrLn $ "   gateway: " <> gwBaseUrl gwCfg
  runCliSeat (gcwRoot cfg) (Seat agentName names (gcwRoot cfg)) backend (Channel mailCommit carryOnEmit)

runCommand :: CommandConfig -> IO ()
runCommand cfg = do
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
  runCliSeat (ccRoot cfg) (Seat agentName names (ccRoot cfg)) backend (Channel mailCommit carryOnEmit)
