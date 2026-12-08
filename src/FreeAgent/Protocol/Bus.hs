{-# LANGUAGE OverloadedStrings #-}

-- | Pure append-only post computations: decoding, selection, graph
-- reconciliation, and stamping. File, lock, and clock effects belong to
-- "FreeAgent.Protocol.BusLog"; waiting belongs to "FreeAgent.Protocol.BusFile".
module FreeAgent.Protocol.Bus
  ( StamperError (..),
    Stamper (..),
    WireGraph,
    loadStamper,
    syncStamper,
    commitStamper,
    decodeLogStrict,
    readSince,
  )
where

import Circuit.Parser.Framing (RowError (..), decodeLog, encodeRow)
import Circuit.Post (Post (..), PostGraph, closePost, deliversTo, fromPosts, insertPost, nextStamp)
import Circuit.Post.Bus (BPost', OBusPost)
import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

data StamperError
  = BadLog RowError
  | DuplicateStamp Natural
  | InvalidCommit Natural
  deriving (Eq, Show)

type WireGraph = PostGraph Text (UTCTime, Text)

data Stamper = Stamper
  { stamperGraph :: WireGraph,
    stamperOffset :: Integer
  }
  deriving (Eq, Show)

loadStamper :: BS.ByteString -> Either StamperError Stamper
loadStamper bytes = do
  stored <- decodeBytes bytes
  graph <- first DuplicateStamp (fromPosts [fmap (ts,) p | (ts, p) <- stored])
  pure (Stamper graph (fromIntegral (BS.length bytes)))

syncStamper :: BS.ByteString -> Stamper -> Either StamperError Stamper
syncStamper bytes state = do
  stored <- decodeBytes bytes
  graph <-
    first DuplicateStamp $
      foldM
        (\current (ts, p) -> insertPost (fmap (ts,) p) current)
        (stamperGraph state)
        stored
  pure
    Stamper
      { stamperGraph = graph,
        stamperOffset = stamperOffset state + fromIntegral (BS.length bytes)
      }

commitStamper :: UTCTime -> (Stamper, OBusPost) -> Either StamperError (Stamper, BPost', BS.ByteString)
commitStamper ts (state, open) = do
  let identity = nextStamp (stamperGraph state)
      p = closePost identity open
      stored = (ts, p)
  if all (< identity) (edge p)
    then Right ()
    else Left (InvalidCommit identity)
  graph <- first DuplicateStamp (insertPost (fmap (ts,) p) (stamperGraph state))
  let bytes = TE.encodeUtf8 (encodeRow stored <> "\n")
  pure (Stamper graph (stamperOffset state + fromIntegral (BS.length bytes)), stored, bytes)

decodeBytes :: BS.ByteString -> Either StamperError [BPost']
decodeBytes = first BadLog . decodeLogStrict . TE.decodeUtf8

decodeLogStrict :: Text -> Either RowError [BPost']
decodeLogStrict = decodeLog

readSince :: [BPost'] -> [Text] -> Natural -> [BPost']
readSince posts names since =
  [ stored
  | stored <- posts,
    node (snd stored) >= since,
    deliversTo (snd stored) names
  ]
