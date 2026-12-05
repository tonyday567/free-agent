{-# LANGUAGE OverloadedStrings #-}

-- | Configurable protocol vocabulary witnesses.
module Axioma.Protocol
  ( protocolTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Post (Post (..))
import Control.Monad (when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import FreeAgent.Cli.Bus (readyPosts)
import FreeAgent.Protocol (Protocol (..), defaultProtocol)

parseTimeText :: Text -> Maybe UTCTime
parseTimeText = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S" . T.unpack

protocolTopic :: Verbosity -> IO [Bool]
protocolTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "custom protocol vocabulary"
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
  sequence
    [ checkV verbosity "a supplied protocol owns kinds, link tokens, and announcement addresses" $
        customReadyIds posts == [50, 58],
      checkV verbosity "custom controls are not silently accepted by the default protocol" $
        map (stamp . snd) (readyPosts defaultProtocol posts) == [],
      checkV verbosity "default kind matching remains exact and case-sensitive" $
        null (readyPosts defaultProtocol [stored 62 "moka" [] [] "task lower", stored 63 "moka" [] [] "Task title"])
    ]
