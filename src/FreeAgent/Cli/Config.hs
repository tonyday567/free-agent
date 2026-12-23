{-# LANGUAGE OverloadedStrings #-}

-- | CLI configuration types and parsers for the unified @free-agent@ executable.
module FreeAgent.Cli.Config
  ( BackendConfig (..),
    BackendTag (..),
    defaultBackendTag,
    HermesConfig (..),
    KimiConfig (..),
    DshConfig (..),
    DshAcpConfig (..),
    LlmConfig (..),
    CommandConfig (..),
    GatewayCliConfig (..),
    AcpCliConfig (..),
    defaultLlmConfig,
    parseHermesConfig,
    parseDshConfig,
    parseDshAcpConfig,
    parseLlmConfig,
    parseCommandConfig,
    swallowedSeatOption,
    parseAcpConfig,
    rootOpt,
    busRootOpt,
    resolveBusRoot,
    resolveSeatRoot,
    resolveSeatRoots,
    namesOpt,
    sessionOpt,
    modelOpt,
    providerOpt,
    reasoningOpt,
  )
where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Options.Applicative
import System.Environment (lookupEnv)

-- ---------------------------------------------------------------------------
-- Backend sum type
-- ---------------------------------------------------------------------------

data BackendTag = HermesTag | KimiTag | GatewayTag
  deriving (Show, Eq)

defaultBackendTag :: BackendTag
defaultBackendTag = HermesTag

data BackendConfig
  = BackendHermes HermesConfig
  | BackendKimi KimiConfig
  | BackendDsh DshConfig
  | BackendDshAcp DshAcpConfig
  | BackendLlm LlmConfig
  | BackendCommand CommandConfig
  | BackendGateway GatewayCliConfig
  | BackendAcp AcpCliConfig
  deriving (Show)

-- ---------------------------------------------------------------------------
-- Config records
-- ---------------------------------------------------------------------------

data HermesConfig = HermesConfig
  { hcRoot :: FilePath,
    hcNames :: [Text],
    hcSessionFile :: Maybe FilePath,
    hcModel :: Maybe Text,
    hcProvider :: Maybe Text,
    hcReasoning :: Maybe Text,
    hcYolo :: Bool
  }
  deriving (Show)

data KimiConfig = KimiConfig
  { kcRoot :: FilePath,
    kcNames :: [Text],
    kcSessionFile :: Maybe FilePath,
    kcModel :: Maybe Text,
    kcProvider :: Maybe Text
  }
  deriving (Show)

data DshConfig = DshConfig
  { dcRoot :: FilePath,
    dcNames :: [Text],
    dcDshPatch :: FilePath,
    dcDshModelPatch :: Maybe FilePath
  }
  deriving (Show)

-- | Persistent dsh ACP seat configuration. Bus root, execution workspace,
-- and dsh session store are deliberately independent and explicit.
data DshAcpConfig = DshAcpConfig
  { dacRoot :: FilePath,
    dacNames :: [Text],
    dacDshPatch :: FilePath,
    dacDshModelPatch :: Maybe FilePath,
    dacDshHome :: FilePath,
    dacWorkspace :: FilePath,
    dacProvider :: Maybe Text,
    dacModel :: Maybe Text,
    dacReasoning :: Maybe Text
  }
  deriving (Show)

data LlmConfig = LlmConfig
  { lcRoot :: FilePath,
    lcNames :: [Text],
    lcModel :: Maybe Text,
    lcBaseUrl :: Text,
    lcKeyEnv :: String
  }
  deriving (Show)

data CommandConfig = CommandConfig
  { ccRoot :: FilePath,
    ccNames :: [Text],
    ccCmd :: FilePath,
    ccArgs :: [String]
  }
  deriving (Show)

data GatewayCliConfig = GatewayCliConfig
  { gcwRoot :: FilePath,
    gcwNames :: [Text],
    gcwBaseUrl :: Text,
    gcwKeyEnv :: String
  }
  deriving (Show)

-- | ACP seat configuration: a persistent 'FreeAgent.Backend.StdPorts' child
-- speaking JSON-RPC over stdio (see "FreeAgent.Backend.Acp").
data AcpCliConfig = AcpCliConfig
  { acRoot :: FilePath,
    acNames :: [Text],
    -- | The ACP executable (default @kimi@; invoked as @kimi acp@).
    acAcpCommand :: FilePath
  }
  deriving (Show)

-- ---------------------------------------------------------------------------
-- Defaults
-- ---------------------------------------------------------------------------

defaultLlmConfig :: LlmConfig
defaultLlmConfig =
  LlmConfig
    { lcRoot = defaultRootSentinel,
      lcNames = [],
      lcModel = Nothing,
      lcBaseUrl = "https://api.deepseek.com/v1",
      lcKeyEnv = "DEEPSEEK_API_KEY"
    }

-- ---------------------------------------------------------------------------
-- Common option parsers
-- ---------------------------------------------------------------------------

-- | Internal parser default, distinct from every explicit --root value.
-- The help text still displays the historical bus/ default.
defaultRootSentinel :: FilePath
defaultRootSentinel = "__FREE_AGENT_DEFAULT_BUS_ROOT__"

rootOpt :: Parser FilePath
rootOpt =
  strOption
    ( long "root"
        <> short 'r'
        <> metavar "ROOT"
        <> value defaultRootSentinel
        <> showDefaultWith (const "bus/")
        <> help "Bus root directory containing log.jsonl"
    )

-- | @bus@-executable root: the default is the current directory, resolved by
-- walking up to the nearest @log.jsonl@. Seats keep the historical @bus/@
-- default in 'rootOpt'; the two executables want different working
-- directories, which is the point of the split.
busRootOpt :: Parser FilePath
busRootOpt =
  strOption
    ( long "root"
        <> short 'r'
        <> metavar "ROOT"
        <> value "."
        <> help "Bus root directory (default: current directory, walking up to the nearest log.jsonl)"
    )

-- | Resolve a seat's board root. An explicit non-default @--root@ wins;
-- otherwise BUS_PATH precedes the one-generation FREE_AGENT_BUS_ROOT alias.
resolveBusRoot :: FilePath -> IO FilePath
resolveBusRoot root
  | root /= defaultRootSentinel = pure root
  | otherwise = do
      busPath <- lookupEnv "BUS_PATH"
      case busPath of
        Just path -> pure path
        Nothing -> do
          legacy <- lookupEnv "FREE_AGENT_BUS_ROOT"
          pure (fromMaybe "bus/" legacy)

-- | FREE_AGENT_PATH is independent of the board root and defaults to the
-- already-resolved board root for one compatibility generation.
resolveSeatRoot :: FilePath -> IO FilePath
resolveSeatRoot boardRoot = fromMaybe boardRoot <$> lookupEnv "FREE_AGENT_PATH"

resolveSeatRoots :: FilePath -> IO (FilePath, FilePath)
resolveSeatRoots root = do
  boardRoot <- resolveBusRoot root
  seatRoot <- resolveSeatRoot boardRoot
  pure (boardRoot, seatRoot)

namesOpt :: Parser [Text]
namesOpt =
  some
    ( option
        (T.pack <$> str)
        ( long "name"
            <> short 'n'
            <> metavar "NAME"
            <> help "Subscriber name (repeatable)"
        )
    )

sessionOpt :: Parser (Maybe FilePath)
sessionOpt =
  optional $
    strOption
      ( long "session"
          <> short 's'
          <> metavar "FILE"
          <> help "Session file (default: ROOT/.sessions/<name>.sid)"
      )

modelOpt :: Parser (Maybe Text)
modelOpt =
  optional $
    option
      (T.pack <$> str)
      ( long "model"
          <> short 'm'
          <> metavar "MODEL"
          <> help "Model passed to the backend"
      )

providerOpt :: Parser (Maybe Text)
providerOpt =
  optional $
    option
      (T.pack <$> str)
      ( long "provider"
          <> metavar "PROVIDER"
          <> help "Provider passed to the backend"
      )

-- | Hermes only: the reasoning level the seat runs at (low, high, xhigh, max,
-- ultra). Absent, the seat inherits @agent.reasoning_effort@ from its hermes
-- config. Forwarded verbatim as @--reasoning@; this CLI does not validate the set.
reasoningOpt :: Parser (Maybe Text)
reasoningOpt =
  optional $
    option
      (T.pack <$> str)
      ( long "reasoning"
          <> metavar "LEVEL"
          <> help "Hermes reasoning level (low|high|xhigh|max|ultra)"
      )

-- ---------------------------------------------------------------------------
-- Backend-specific parsers
-- ---------------------------------------------------------------------------

parseHermesConfig :: Parser HermesConfig
parseHermesConfig =
  HermesConfig
    <$> rootOpt
    <*> namesOpt
    <*> sessionOpt
    <*> modelOpt
    <*> providerOpt
    <*> reasoningOpt
    <*> yoloOpt
  where
    yoloOpt = not <$> switch (long "no-yolo" <> help "Do not pass --yolo to hermes")

parseDshConfig :: Parser DshConfig
parseDshConfig =
  DshConfig
    <$> rootOpt
    <*> namesOpt
    <*> dshPatchOpt
    <*> optional dshModelPatchOpt
  where
    dshPatchOpt =
      strOption
        ( long "dsh-patch"
            <> metavar "PATCH.yml"
            <> help "DSH base patch file"
        )
    dshModelPatchOpt =
      strOption
        ( long "dsh-model-patch"
            <> metavar "MODEL.yml"
            <> help "DSH model override patch file"
        )

parseDshAcpConfig :: Parser DshAcpConfig
parseDshAcpConfig =
  DshAcpConfig
    <$> rootOpt
    <*> namesOpt
    <*> dshPatchOpt
    <*> optional dshModelPatchOpt
    <*> dshHomeOpt
    <*> workspaceOpt
    <*> providerOpt
    <*> modelOpt
    <*> dshReasoningOpt
  where
    dshReasoningOpt =
      optional $
        option
          (T.pack <$> str)
          ( long "reasoning"
              <> metavar "LEVEL"
              <> help "Reasoning effort advertised by the DSH session (for example off|low|high|max)"
          )
    dshPatchOpt =
      strOption
        ( long "dsh-patch"
            <> metavar "PATCH.yml"
            <> help "DSH base patch file"
        )
    dshModelPatchOpt =
      strOption
        ( long "dsh-model-patch"
            <> metavar "MODEL.yml"
            <> help "DSH model override patch file"
        )
    dshHomeOpt =
      strOption
        ( long "dsh-home"
            <> metavar "DIR"
            <> help "Isolated DSH_HOME for this seat"
        )
    workspaceOpt =
      strOption
        ( long "workspace"
            <> metavar "DIR"
            <> help "Execution workspace, separate from the bus root"
        )

parseLlmConfig :: Parser LlmConfig
parseLlmConfig =
  LlmConfig
    <$> rootOpt
    <*> namesOpt
    <*> modelOpt
    <*> baseUrlOpt
    <*> keyEnvOpt
  where
    baseUrlOpt =
      option
        (T.pack <$> str)
        ( long "base-url"
            <> metavar "URL"
            <> value (lcBaseUrl defaultLlmConfig)
            <> showDefault
            <> help "OpenAI-compatible API base URL"
        )
    keyEnvOpt =
      strOption
        ( long "key-env"
            <> metavar "NAME"
            <> value (lcKeyEnv defaultLlmConfig)
            <> showDefault
            <> help "Environment variable holding the API key"
        )

parseCommandConfig :: Parser CommandConfig
parseCommandConfig =
  CommandConfig
    <$> rootOpt
    <*> namesOpt
    <*> cmdOpt
    <*> argsOpt
  where
    cmdOpt =
      strOption
        ( long "cmd"
            <> metavar "CMD"
            <> help "External command to invoke per post"
        )
    argsOpt =
      many
        ( argument
            str
            (metavar "ARG..." <> help "Arguments passed to CMD")
        )

-- | Seat options that lose their meaning when they are written after @--@.
--
-- Everything after @--@ is the command's argv, so a seat flag placed there is
-- handed to the command and never reaches the parser. The result is a seat
-- that runs without the flag it appears to carry, and the only trace is the
-- banner printing the resolved argv.
--
-- >>> swallowedSeatOption ["ack", "--name", "seat"]
-- ["--name"]
-- >>> swallowedSeatOption ["-c", "echo hi"]
-- []
-- >>> swallowedSeatOption ("--root" : [])
-- ["--root"]
swallowedSeatOption :: [String] -> [String]
swallowedSeatOption = filter (`elem` seatFlags)
  where
    seatFlags =
      [ "-r",
        "--root",
        "-n",
        "--name",
        "--cmd"
      ]

parseAcpConfig :: Parser AcpCliConfig
parseAcpConfig =
  AcpCliConfig
    <$> rootOpt
    <*> namesOpt
    <*> acpCmdOpt
  where
    acpCmdOpt =
      strOption
        ( long "acp-cmd"
            <> metavar "CMD"
            <> value "kimi"
            <> showDefault
            <> help "ACP executable (run as CMD acp)"
        )
