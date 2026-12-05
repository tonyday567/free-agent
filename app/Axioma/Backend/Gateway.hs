{-# LANGUAGE OverloadedStrings #-}

-- | Gateway SSE frame-decoding witnesses.
module Axioma.Backend.Gateway
  ( gatewayTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Parser.Json (Json (..))
import Control.Monad (when)
import Data.ByteString.Char8 qualified as BSC
import FreeAgent.Backend.Gateway (parseSseFrame)

gatewayTopic :: Verbosity -> IO [Bool]
gatewayTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "gateway SSE frame decoding"
  g1 <-
    checkV verbosity "G1 event names and JSON data are decoded with optional whitespace" $
      parseSseFrame (BSC.pack "event: assistant.delta\ndata:   {\"delta\":\"hello\"}")
        == Just ("assistant.delta", JObject [("delta", JString "hello")])
  g2 <-
    checkV verbosity "G2 comments and incomplete frames are ignored" $
      all
        (== Nothing)
        [ parseSseFrame (BSC.pack ": keep-alive"),
          parseSseFrame (BSC.pack "event: done"),
          parseSseFrame (BSC.pack "data: {}")
        ]
  g3 <-
    checkV verbosity "G3 malformed JSON is ignored" $
      parseSseFrame (BSC.pack "event: done\ndata: {") == Nothing
  pure [g1, g2, g3]
