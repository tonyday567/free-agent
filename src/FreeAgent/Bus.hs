{-# LANGUAGE OverloadedStrings #-}

-- | Concrete text posts, their canonical JSON and JSONL codec, and pure
-- append-only post computations. File, lock, clock, and waiting effects belong
-- to "FreeAgent.Bus.Log" and "FreeAgent.Bus.File".
--
-- A stored row carries @id@, @ts@, @from@, @to@, @edge@ and @post@. Timestamps
-- use second-precision UTC in @%Y-%m-%dT%H:%M:%S@ form. Unknown fields are
-- ignored. Authors and recipients are possibly empty lists of text names.
-- Legacy singleton string authors are accepted on decode; legacy @thread@ is
-- not.
--
-- Logs are oldest first. Decoding ignores blank rows and rejects the first
-- malformed row with its one-based row number, zero-based character offset,
-- and reason. A malformed row is never silently dropped. Duplicate identities
-- are accepted by the per-row codec and rejected when the dense store is
-- built.
module FreeAgent.Bus
  ( Name,
    BusPost,
    OBusPost,
    BPost,
    BPost',
    encodePost,
    decodePost,
    decodeOPost,
    encodeUTCTime,
    decodeUTCTime,
    RowError (..),
    encodeRow,
    decodeRow,
    encodeLog,
    decodeLog,
    StamperError (..),
    Stamper (..),
    WireGraph,
    deliversTo,
    fromCommitted,
    loadStamper,
    syncStamper,
    commitStamper,
    stamperPosts,
    decodeLogStrict,
    readSince,
  )
where

import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Circuit.Parser.Json.Lexer qualified as Lexer
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Maybe (catMaybes)
import Data.Scientific (Scientific, base10Exponent, coefficient)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, defaultTimeLocale, formatTime, parseTimeM)
import Data.Vector qualified as V
import Bus.Post (Post (..), Store, StoreError, emptyStore, insertMany, insertPost, nextStamp, stamp, unStamped)
import Bus.Post qualified as Post

type Name = Text

-- | A stored post: the stamp is an index, so it is always present.
type BusPost = Post Int [] Name Text

-- | An open post awaiting its stamp: @node@ is 'Nothing' until 'stamp'
-- places it. The same type as 'BusPost', so the open and stored cases are one
-- representation rather than two.
type OBusPost = Post Int [] Name Text

type BPost meta = (meta, BusPost)

type BPost' = BPost UTCTime

encodePost :: BusPost -> Json
encodePost = JObject . postFields

decodePost :: Json -> Either Text BusPost
decodePost (JObject fields) = decodePostFields fields
decodePost _ = Left "post: expected object"

decodeOPost :: Json -> Either Text OBusPost
decodeOPost (JObject fields) = decodeOPostFields fields
decodeOPost _ = Left "post: expected object"

encodeUTCTime :: UTCTime -> Json
encodeUTCTime = JString . formatTimestamp

decodeUTCTime :: Json -> Either Text UTCTime
decodeUTCTime (JString value) =
  maybe
    (Left "ts: expected %Y-%m-%dT%H:%M:%S UTC timestamp")
    Right
    (parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S" (T.unpack value))
decodeUTCTime _ = Left "ts: expected string"

-- | The stored fields of a row, in @id@, @from@, @to@, @edge@, @post@ order.
-- Placement precedes encoding, so a stored row always carries its stamp; an
-- unplaced post would encode as id zero, which no write path produces.
postFields :: BusPost -> [(Text, Json)]
postFields p =
  [ ("id", identityNumber (maybe 0 id (node p))),
    ("from", JArray (V.fromList (JString <$> from p))),
    ("to", JArray (V.fromList (JString <$> to p))),
    ("edge", JArray (V.fromList (identityNumber <$> edge p))),
    ("post", JString (post p))
  ]

decodePostFields :: [(Text, Json)] -> Either Text BusPost
decodePostFields fields = do
  i <- required "id" fields >>= postIdentity
  open <- decodeOPostFields fields
  pure (stamp i open)

decodeOPostFields :: [(Text, Json)] -> Either Text OBusPost
decodeOPostFields fields = do
  authors <- authorsField fields
  audience <- arrayField "to" (text "to") fields
  provenance <- edgeField fields
  content <- required "post" fields >>= text "post"
  pure (unStamped authors audience provenance content)

data RowError = RowError
  { rowNumber :: Int,
    rowOffset :: Int,
    rowReason :: Text
  }
  deriving (Eq, Show)

encodeRow :: BPost' -> Text
encodeRow (timestamp, p) =
  TE.decodeUtf8 (encodeJson (JObject (("ts", encodeUTCTime timestamp) : postFields p)))

decodeRow :: Text -> Either Text BPost'
decodeRow line =
  case decodeJson (TE.encodeUtf8 line) of
    Left err -> Left (syntaxError (TE.encodeUtf8 line) err)
    Right (JObject fields) -> do
      timestamp <- required "ts" fields >>= decodeUTCTime
      p <- decodePostFields fields
      pure (timestamp, p)
    Right _ -> Left "row: expected object"

syntaxError :: BS.ByteString -> String -> Text
syntaxError bytes err =
  case Lexer.runJsonLexerBS bytes of
    Left (offset, reason) ->
      T.pack err <> " at byte " <> T.pack (show offset) <> ": " <> T.pack reason
    Right _ -> T.pack err

encodeLog :: [BPost'] -> Text
encodeLog = T.unlines . fmap encodeRow

decodeLog :: Text -> Either RowError [BPost']
decodeLog content = catMaybes <$> traverse decodeAt rows
  where
    lines' = T.lines content
    offsets = scanl (\offset line -> offset + T.length line + 1) 0 lines'
    rows = zip3 [1 ..] offsets lines'
    decodeAt (row, offset, line)
      | T.null (T.strip line) = Right Nothing
      | otherwise =
          either
            (Left . RowError row offset)
            (Right . Just)
            (decodeRow line)

formatTimestamp :: UTCTime -> Text
formatTimestamp = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S"

required :: Text -> [(Text, Json)] -> Either Text Json
required key fields =
  case values key fields of
    [value] -> Right value
    [] -> Left (key <> ": missing")
    _ -> Left (key <> ": duplicate")

values :: Text -> [(Text, Json)] -> [Json]
values key fields = [value | (key', value) <- fields, key == key']

arrayField :: Text -> (Json -> Either Text a) -> [(Text, Json)] -> Either Text [a]
arrayField key decode fields =
  required key fields >>= \value ->
    case value of
      JArray items -> traverse decode (V.toList items)
      _ -> Left (key <> ": expected array")

text :: Text -> Json -> Either Text Text
text _ (JString value) = Right value
text key _ = Left (key <> ": expected string")

authorsField :: [(Text, Json)] -> Either Text [Text]
authorsField fields =
  required "from" fields >>= \case
    JArray items -> traverse (text "from") (V.toList items)
    value@(JString _) -> pure <$> text "from" value
    _ -> Left "from: expected string or array"

edgeField :: [(Text, Json)] -> Either Text [Int]
edgeField = arrayField "edge" postIdentity

postIdentity :: Json -> Either Text Int
postIdentity (JNumber value) =
  maybe (Left "id/edge: expected nonnegative integer") Right (wholeNumber value)
postIdentity _ = Left "id/edge: expected number"

identityNumber :: Int -> Json
identityNumber i = JNumber (fromIntegral i)

wholeNumber :: Scientific -> Maybe Int
wholeNumber value
  | c < 0 = Nothing
  | e >= 0 = Just (fromInteger (c * 10 ^ e))
  | r == 0 = Just (fromInteger q)
  | otherwise = Nothing
  where
    c = coefficient value
    e = base10Exponent value
    (q, r) = c `divMod` (10 ^ negate e)

data StamperError
  = BadLog RowError
  | DuplicateStamp Int
  | InvalidCommit Int
  deriving (Eq, Show)

-- | The stored graph is the dense store: position @i@ holds the post stamped
-- @i@, and placement is append-only.
type WireGraph meta = Store Name (meta, Text)

data Stamper meta = Stamper
  { stamperGraph :: WireGraph meta,
    stamperOffset :: Integer,
    -- Newest first; 'stamperPosts' supplies the chronological projection.
    stamperEntries :: [BPost meta]
  }
  deriving (Eq, Show)

-- | A store refusal read as a stamper error: a taken stamp stays a duplicate,
-- while a gap or an unplaced post is an invalid commit.
commitError :: WireGraph meta -> StoreError -> StamperError
commitError graph = \case
  Post.DuplicateStamp i -> DuplicateStamp i
  Post.GapStamp i -> InvalidCommit i
  Post.Unstamped -> InvalidCommit (nextStamp graph)

fromCommitted :: [BPost meta] -> Either StamperError (Stamper meta)
fromCommitted entries = do
  graph <- first (commitError emptyStore) (insertMany [fmap (meta,) p | (meta, p) <- entries] emptyStore)
  pure (Stamper graph 0 (reverse entries))

loadStamper :: BS.ByteString -> Either StamperError (Stamper UTCTime)
loadStamper bytes = do
  stored <- decodeBytes bytes
  state <- fromCommitted stored
  pure state {stamperOffset = fromIntegral (BS.length bytes)}

syncStamper :: BS.ByteString -> Stamper UTCTime -> Either StamperError (Stamper UTCTime)
syncStamper bytes state = do
  stored <- decodeBytes bytes
  graph <-
    first (commitError (stamperGraph state)) $
      insertMany
        [fmap (ts,) p | (ts, p) <- stored]
        (stamperGraph state)
  pure
    Stamper
      { stamperGraph = graph,
        stamperOffset = stamperOffset state + fromIntegral (BS.length bytes),
        stamperEntries = reverse stored <> stamperEntries state
      }

commitStamper :: meta -> (Stamper meta, OBusPost) -> Either StamperError (Stamper meta, BPost meta)
commitStamper metadata (state, open) = do
  let identity = nextStamp (stamperGraph state)
      p = stamp identity open
      stored = (metadata, p)
  if all (< identity) (edge p)
    then Right ()
    else Left (InvalidCommit identity)
  graph <- first (commitError (stamperGraph state)) (insertPost (fmap (metadata,) p) (stamperGraph state))
  pure
    ( Stamper
        { stamperGraph = graph,
          stamperOffset = stamperOffset state,
          stamperEntries = stored : stamperEntries state
        },
      stored
    )

stamperPosts :: Stamper meta -> [BPost meta]
stamperPosts = reverse . stamperEntries

decodeBytes :: BS.ByteString -> Either StamperError [BPost']
decodeBytes = first BadLog . decodeLogStrict . TE.decodeUtf8

decodeLogStrict :: Text -> Either RowError [BPost']
decodeLogStrict = decodeLog

-- | Whether any subscription occurs in the explicit routes of a post.
--
-- Migrated from @Circuit.Post@ (runner decision, 21 Dec 2026): delivery is
-- audience intersection over @to@, with no null, discard, or broadcast
-- sentinel; wire compatibility conventions belong to codecs.
deliversTo :: (Eq name, Foldable f) => Post stamp f name post -> [name] -> Bool
deliversTo p subs = any (`elem` to p) subs

readSince :: Stamper meta -> [Text] -> Int -> [BPost meta]
readSince state names since =
  [ stored
  | stored <- reverse (takeWhile atOrAfter (stamperEntries state)),
    deliversTo (snd stored) names
  ]
  where
    atOrAfter entry = maybe False (>= since) (node (snd entry))
