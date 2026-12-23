{-# LANGUAGE OverloadedStrings #-}

-- | Canonical post and JSONL codec witnesses.
module Axioma.Protocol.Bus.Codec
  ( codecTopic,
  )
where

import Axioma.Run (check)
import Circuit.Parser.Json (Json (..), decodeJson, encodeJson)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (UTCTime, defaultTimeLocale, parseTimeM)
import Data.Vector qualified as V
import FreeAgent.Bus
import Bus.Post (Post (..), stamp)

codecTopic :: IO [Bool]
codecTopic = traverse (\(name, verdict) -> check name verdict) codecCases

codecCheck :: (Eq a) => String -> a -> a -> (String, Bool)
codecCheck name expected actual = (name, expected == actual)

codecTime :: UTCTime
codecTime =
  fromMaybe (error "axioma: invalid fixed timestamp") $
    parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S" "2026-08-03T23:10:25"

stored :: BPost'
stored =
  (,)
    codecTime
    (Post ["kimi"] ["yin", "stack-org"] (Just 42) [3, 5] "hello \nworld ♪")

plainWirePost :: BPost'
plainWirePost =
  (,)
    codecTime
    (Post ["a"] ["b"] (Just 7) [2] "body")

discardWirePost :: BPost'
discardWirePost =
  (,)
    codecTime
    (Post ["a"] [] (Just 7) [2] "body")

anonymousWirePost :: BPost'
anonymousWirePost =
  (,)
    codecTime
    (Post [] ["b"] (Just 7) [2] "body")

emptyNameWirePost :: BPost'
emptyNameWirePost =
  (,)
    codecTime
    (Post [""] [""] (Just 7) [2] "body")

secondWirePost :: BPost'
secondWirePost =
  (,)
    codecTime
    (Post ["yin"] ["kimi"] (Just 43) [] "next")

-- | The August fleet log's single malformed row, verbatim
-- (@~/.config/free-agent-bus/log.jsonl@, line 269): a null id and a
-- fractional-second UTC offset timestamp in one line.
augustNullIdRow :: T.Text
augustNullIdRow =
  "{\"id\": null, \"ts\": \"2026-08-07T01:01:14.369092+00:00\", \"from\": \"scanner-4\", \"to\": [\"pitboss\"], \"thread\": [], \"body\": \"scanner-4 DONE: archive-dag-report-scanner-4.md — posts 133..176, lines 133..176\"}"

-- | The August failure at its original position. Two hundred sixty-eight valid
-- rows precede the verbatim bad row; padding the last valid post puts its
-- zero-based character offset at 291893 without shipping a generated fixture.
augustFleetLog :: T.Text
augustFleetLog =
  T.replicate 267 prefixUnit
    <> changedRow "post" (JString (T.replicate augustPadding "x"))
    <> "\n"
    <> augustNullIdRow
  where
    prefixUnit = encodeRow stored <> "\n"
    emptyPostUnit = changedRow "post" (JString "") <> "\n"
    augustPadding = 291893 - 267 * T.length prefixUnit - T.length emptyPostUnit

storedFields :: [(T.Text, Json)]
storedFields = case decodeJson (encodeUtf8 (encodeRow stored)) of
  Right (JObject fields) -> fields
  _ -> error "axioma: encodeRow produced a non-object"

plainFields :: [(T.Text, Json)]
plainFields = case decodeJson (encodeUtf8 (encodeRow plainWirePost)) of
  Right (JObject fields) -> fields
  _ -> error "axioma: encodeRow produced a non-object"

objectRow :: [(T.Text, Json)] -> T.Text
objectRow = decodeUtf8 . encodeJson . JObject

changedRow :: T.Text -> Json -> T.Text
changedRow = changedFields storedFields

changedPlainRow :: T.Text -> Json -> T.Text
changedPlainRow = changedFields plainFields

changedFields :: [(T.Text, Json)] -> T.Text -> Json -> T.Text
changedFields fields key new =
  objectRow [(key', if key == key' then new else old) | (key', old) <- fields]

rejectAt :: String -> Int -> Int -> T.Text -> (String, Bool)
rejectAt name expectedRow expectedOffset input =
  case decodeLog input of
    Left (RowError row offset _) -> codecCheck name (expectedRow, expectedOffset) (row, offset)
    Right _ -> (name, False)

rejectRow :: String -> RowError -> T.Text -> (String, Bool)
rejectRow name expected input =
  case decodeLog input of
    Left err -> codecCheck name expected err
    Right _ -> (name, False)

codecCases :: [(String, Bool)]
codecCases =
  [ codecCheck "bus post roundtrip" (Right (snd stored)) (decodePost (encodePost (snd stored))),
    codecCheck "bus open post roundtrip" (Right (snd stored)) (fmap (stamp 42) (decodeOPost (encodePost (snd stored)))),
    codecCheck "bus timestamp roundtrip" (Right codecTime) (decodeUTCTime (encodeUTCTime codecTime)),
    codecCheck "bus row roundtrip" (Right stored) (decodeRow (encodeRow stored)),
    codecCheck "bus plain roundtrip" (Right plainWirePost) (decodeRow (encodeRow plainWirePost)),
    codecCheck "bus anonymous authors roundtrip" (Right anonymousWirePost) (decodeRow (encodeRow anonymousWirePost)),
    codecCheck
      "bus legacy singleton author decode"
      (Right plainWirePost)
      (decodeRow (objectRow (("from", JString "a") : filter ((/= "from") . fst) plainFields))),
    rejectAt
      "bus legacy thread rejected"
      1
      0
      (objectRow (("thread", JArray (V.fromList [JNumber 2])) : filter ((/= "edge") . fst) plainFields)),
    rejectAt
      "bus legacy body rejected"
      1
      0
      (objectRow (("body", JString "legacy") : filter ((/= "post") . fst) plainFields)),
    codecCheck
      "bus empty names decode unchanged"
      (Right emptyNameWirePost)
      (decodeRow (objectRow (("from", JString "") : ("to", JArray (V.fromList [JString ""])) : filter ((`notElem` ["from", "to"]) . fst) plainFields))),
    codecCheck
      "bus mixed empty recipient is preserved"
      (Right ["yin", ""])
      (fmap (to . snd) (decodeRow (changedPlainRow "to" (JArray (V.fromList [JString "yin", JString ""]))))),
    codecCheck
      "bus empty recipient delivers to the empty name"
      (Right True)
      (fmap (\stored' -> deliversTo (snd stored') [""]) (decodeRow (encodeRow emptyNameWirePost))),
    codecCheck
      "bus empty audience delivers nowhere"
      (Right False)
      (fmap (\stored' -> deliversTo (snd stored') ["a", "b"]) (decodeRow (encodeRow discardWirePost))),
    codecCheck
      "bus empty audience does not deliver to the empty subscription"
      (Right False)
      (fmap (\stored' -> deliversTo (snd stored') [""]) (decodeRow (encodeRow discardWirePost))),
    codecCheck
      "bus named recipient delivers"
      (Right True)
      (fmap (\stored' -> deliversTo (snd stored') ["b"]) (decodeRow (encodeRow plainWirePost))),
    codecCheck "bus integral decimal id" (Right stored) (decodeRow (changedRow "id" (JNumber 42.0))),
    codecCheck
      "bus oldest-first encoding"
      (encodeRow stored <> "\n" <> encodeRow secondWirePost <> "\n")
      (encodeLog [stored, secondWirePost]),
    codecCheck
      "bus oldest-first decoding and blank rows"
      (Right [stored, secondWirePost])
      (decodeLog ("\n" <> encodeRow stored <> "\n \t\n" <> encodeRow secondWirePost)),
    rejectAt "bus mixed recipients" 1 0 (changedRow "to" (JArray (V.fromList [JString "yin", JNumber 0, JString "dropped"]))),
    rejectAt "bus mixed parents" 1 0 (changedRow "edge" (JArray (V.fromList [JNumber 3, JString "discarded"]))),
    rejectAt "bus negative parent" 1 0 (changedRow "edge" (JNumber (-1))),
    rejectAt "bus fractional parent" 1 0 (changedRow "edge" (JNumber 1.5)),
    rejectAt "bus negative id" 1 0 (changedRow "id" (JNumber (-1))),
    rejectRow "bus null id row error triple" (RowError 1 0 "id/edge: expected number") (changedRow "id" JNull),
    rejectAt "bus fractional id" 1 0 (changedRow "id" (JNumber 42.5)),
    rejectAt "bus sender type" 1 0 (changedRow "from" (JBool True)),
    rejectAt "bus timestamp type" 1 0 (changedRow "ts" (JNumber 0)),
    rejectAt "bus malformed timestamp" 1 0 (changedRow "ts" (JString "not-a-time")),
    codecCheck "bus legacy channel is ignored as an unknown field" (Right stored) (decodeRow (changedRow "channel" (JBool False))),
    rejectAt "bus recipients type" 1 0 (changedRow "to" (JString "yin")),
    rejectAt "bus parents type" 1 0 (changedRow "edge" (JObject [])),
    rejectAt "bus post content type" 1 0 (changedRow "post" (JNumber 1)),
    rejectAt "bus missing recipients" 1 0 (objectRow (filter ((/= "to") . fst) storedFields)),
    rejectAt "bus missing id" 1 0 (objectRow (filter ((/= "id") . fst) storedFields)),
    rejectAt "bus missing timestamp" 1 0 (objectRow (filter ((/= "ts") . fst) storedFields)),
    rejectAt "bus missing sender" 1 0 (objectRow (filter ((/= "from") . fst) storedFields)),
    rejectAt "bus missing post content" 1 0 (objectRow (filter ((/= "post") . fst) storedFields)),
    rejectAt "bus duplicate id" 1 0 (objectRow (storedFields ++ [("id", JNumber 42)])),
    rejectAt "bus legacy triple rejected" 1 0 "{\"ts\":\"2026-08-03T12:00:00\",\"sender\":\"kimi\",\"body\":\"legacy\"}",
    rejectAt "bus legacy bracket rejected" 1 0 "[2026-08-03T12:00:00] kimi: legacy",
    rejectAt "bus august null-id row" 1 0 augustNullIdRow,
    rejectRow
      "bus august fleet row error triple"
      (RowError 269 291893 "ts: expected %Y-%m-%dT%H:%M:%S UTC timestamp")
      augustFleetLog,
    rejectAt
      "bus malformed JSON row and character offset"
      3
      (T.length (encodeRow stored) + 2)
      (encodeRow stored <> "\n\n{\"id\":"),
    rejectRow
      "bus timestamp row error triple"
      (RowError 2 (T.length (encodeRow stored) + 1) "ts: expected %Y-%m-%dT%H:%M:%S UTC timestamp")
      (encodeRow stored <> "\n" <> changedRow "ts" (JString "2026-08-07T01:01:14.369092+00:00")),
    codecCheck
      "bus syntax error names a byte offset"
      (Left "invalid JSON at byte 10: unterminated string")
      (decodeRow "{\"id\":\"abc")
  ]
