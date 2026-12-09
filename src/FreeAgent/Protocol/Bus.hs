-- | Pure append-only post computations: decoding, selection, graph
-- reconciliation, and stamping. File, lock, clock, and waiting effects belong
-- to "FreeAgent.Protocol.BusLog" and "FreeAgent.Protocol.BusFile".
module FreeAgent.Protocol.Bus
  ( StamperError (..),
    Stamper (..),
    WireGraph,
    fromCommitted,
    loadStamper,
    syncStamper,
    commitStamper,
    stamperPosts,
    decodeLogStrict,
    readSince,
  )
where

import Circuit.Parser.Framing (RowError (..), decodeLog)
import Circuit.Post (Post (..), PostGraph, closePost, deliversTo, fromPosts, insertPost, nextStamp)
import Circuit.Post.Bus (BPost, BPost', OBusPost)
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

type WireGraph meta = PostGraph Text (meta, Text)

data Stamper meta = Stamper
  { stamperGraph :: WireGraph meta,
    stamperOffset :: Integer,
    stamperEntries :: [BPost meta]
  }
  deriving (Eq, Show)

fromCommitted :: [BPost meta] -> Either StamperError (Stamper meta)
fromCommitted entries = do
  graph <- first DuplicateStamp (fromPosts [fmap (meta,) p | (meta, p) <- entries])
  pure (Stamper graph 0 entries)

loadStamper :: BS.ByteString -> Either StamperError (Stamper UTCTime)
loadStamper bytes = do
  stored <- decodeBytes bytes
  state <- fromCommitted stored
  pure state {stamperOffset = fromIntegral (BS.length bytes)}

syncStamper :: BS.ByteString -> Stamper UTCTime -> Either StamperError (Stamper UTCTime)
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
        stamperOffset = stamperOffset state + fromIntegral (BS.length bytes),
        stamperEntries = stamperEntries state <> stored
      }

commitStamper :: meta -> (Stamper meta, OBusPost) -> Either StamperError (Stamper meta, BPost meta)
commitStamper metadata (state, open) = do
  let identity = nextStamp (stamperGraph state)
      p = closePost identity open
      stored = (metadata, p)
  if all (< identity) (edge p)
    then Right ()
    else Left (InvalidCommit identity)
  graph <- first DuplicateStamp (insertPost (fmap (metadata,) p) (stamperGraph state))
  pure
    ( Stamper
        { stamperGraph = graph,
          stamperOffset = stamperOffset state,
          stamperEntries = stamperEntries state <> [stored]
        },
      stored
    )

stamperPosts :: Stamper meta -> [BPost meta]
stamperPosts = stamperEntries

decodeBytes :: BS.ByteString -> Either StamperError [BPost']
decodeBytes = first BadLog . decodeLogStrict . TE.decodeUtf8

decodeLogStrict :: Text -> Either RowError [BPost']
decodeLogStrict = decodeLog

readSince :: [BPost meta] -> [Text] -> Natural -> [BPost meta]
readSince posts names since =
  [ stored
  | stored <- posts,
    node (snd stored) >= since,
    deliversTo (snd stored) names
  ]
