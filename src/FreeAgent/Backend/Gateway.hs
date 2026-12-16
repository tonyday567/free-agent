{-# LANGUAGE OverloadedStrings #-}

-- | Hermes gateway api_server session creation and SSE frame decoding.
--
-- Auth is a Bearer token read from the environment variable named by
-- 'gwKeyEnv' (default @API_SERVER_KEY@, the platform's own convention).
--
-- Probe card: @coffee\/loom\/next-yin.md@ ("hermes server (api_server :8642)").
module FreeAgent.Backend.Gateway
  ( GatewayConfig (..),
    defaultGatewayConfig,
    GatewayClient (..),
    openGateway,
    parseSseFrame,
  )
where

import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Control.Exception (throwIO)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Network.HTTP.Client
import Network.HTTP.Types (RequestHeaders)
import Network.HTTP.Types.Status (statusCode)
import System.Environment (lookupEnv)
import Prelude

-- ---------------------------------------------------------------------------
-- Configuration
-- ---------------------------------------------------------------------------

-- | Where the api_server is and how to authenticate to it.
data GatewayConfig = GatewayConfig
  { -- | Base URL, e.g. @http:\/\/127.0.0.1:8642@.
    gwBaseUrl :: Text,
    -- | Environment variable holding the Bearer key.
    gwKeyEnv :: String,
    -- | Working directory pinned on the server-side session (@\".\"@ keeps the
    -- server's own cwd).
    gwCwd :: FilePath
  }
  deriving (Show, Eq)

defaultGatewayConfig :: GatewayConfig
defaultGatewayConfig =
  GatewayConfig
    { gwBaseUrl = "http://127.0.0.1:8642/p/pit",
      gwKeyEnv = "API_SERVER_KEY",
      gwCwd = "."
    }

-- ---------------------------------------------------------------------------
-- Client
-- ---------------------------------------------------------------------------

-- | A live api_server session.
data GatewayClient = GatewayClient
  { gcConfig :: GatewayConfig,
    gcManager :: Manager,
    gcKey :: BS.ByteString,
    gcSessionId :: Text
  }

-- | Read the Bearer key from 'gwKeyEnv' and create a server-side session.
openGateway :: GatewayConfig -> IO GatewayClient
openGateway cfg = do
  mKey <- lookupEnv (gwKeyEnv cfg)
  key <- case mKey of
    Nothing -> throwIO (userError ("🔴 " <> gwKeyEnv cfg <> " environment variable not set"))
    Just k -> pure (BSC.pack k)
  mgr <- newManager defaultManagerSettings {managerResponseTimeout = responseTimeoutNone}
  req0 <- parseRequest (T.unpack (gwBaseUrl cfg) <> "/api/sessions")
  let req =
        req0
          { method = "POST",
            requestHeaders = hdrs key,
            requestBody = RequestBodyLBS (BL.fromStrict (encodeJson (JObject [("cwd", JString (T.pack (gwCwd cfg)))])))
          }
  resp <- httpLbs req mgr
  let status = statusCode (responseStatus resp)
  if status < 200 || status >= 300
    then throwIO (userError ("🔴 api_server session create: HTTP " <> show status))
    else case decodeJson (BL.toStrict (responseBody resp)) of
      Left e -> throwIO (userError ("🔴 api_server session create: " <> e))
      Right v -> do
        let sid = textAt ["session", "id"] v
        if T.null sid
          then throwIO (userError "🔴 api_server session create: no session.id in response")
          else pure (GatewayClient cfg mgr key sid)

-- ---------------------------------------------------------------------------
-- SSE framing
-- ---------------------------------------------------------------------------

-- | Parse one SSE event frame (@event: x\\ndata: {…}@) into the event name
-- and decoded JSON payload.  'Nothing' for comment\/keep-alive frames.
parseSseFrame :: BS.ByteString -> Maybe (Text, Json)
parseSseFrame f = do
  let ls = BSC.lines f
  ev <- listToMaybe [BSC.drop 6 l | l <- ls, "event:" `BS.isPrefixOf` l]
  dat <- listToMaybe [BSC.drop 5 l | l <- ls, "data:" `BS.isPrefixOf` l]
  v <- either (const Nothing) Just (decodeJson (BSC.dropWhile (== ' ') dat))
  pure (decodeUtf8 (BSC.dropWhile (== ' ') ev), v)
  where
    listToMaybe [] = Nothing
    listToMaybe (x : _) = Just x

-- ---------------------------------------------------------------------------
-- Internal helpers
-- ---------------------------------------------------------------------------

hdrs :: BS.ByteString -> RequestHeaders
hdrs key = [("Authorization", "Bearer " <> key), ("Content-Type", "application/json")]

textAt :: [Text] -> Json -> Text
textAt path v = go path v
  where
    go [] (JString t) = t
    go [] _ = ""
    go (p : ps) (JObject o) = maybe "" (go ps) (lookup p o)
    go _ _ = ""
