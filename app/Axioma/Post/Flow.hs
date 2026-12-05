{-# LANGUAGE OverloadedStrings #-}

module Axioma.Post.Flow (flowTopic) where

import Circuit.Axioma.Test (Verbosity, checkV)
import Circuit.Parser.Framing (TimedPost)
import Circuit.Parser.Json (Json (..), decodeJson)
import Circuit.Post (PendingPost, Post (..))
import Control.Monad (forM)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime (..), addUTCTime, defaultTimeLocale, fromGregorian, parseTimeM)
import Data.Vector qualified as V
import FreeAgent.Post.Flow
import Numeric.Natural (Natural)
import Prelude

flowTopic :: Verbosity -> IO [Bool]
flowTopic verbosity = do
  ancestry <- ancestryFlowWitnesses verbosity
  flow <- flowWitnesses verbosity
  pure (ancestry <> flow)

mk :: Text -> Text -> PendingPost Natural [] Text Text
mk b f i = Post i [f] [] [] b

mkPosts :: [TimedPost]
mkPosts =
  let now = UTCTime (fromGregorian 2026 1 1) 0
      at ts i b f = (addUTCTime ts now, mk b f i)
   in [ at 0 0 "standing by" "alice",
        at 60 1 "fixed the bug" "bob",
        at 120 2 "ack" "alice",
        at 180 3 "random thought" "carol",
        at 240 4 "DONE: src/Foo.hs" "bob",
        at 300 5 "waiting on results" "alice",
        at 360 6 "🟢 shipped" "bob"
      ]

frameId :: TimedPost -> Natural
frameId = stamp . snd

-- | Second-precision UTC, the shape the framing module reads and writes.
parseTimeText :: Text -> Maybe UTCTime
parseTimeText = parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S" . T.unpack

ancestryFlowWitnesses :: Verbosity -> IO [Bool]
ancestryFlowWitnesses verbosity = do
  let stored i ancestors = case parseTimeText "2026-10-28T00:00:00" of
        Just ts -> (ts, Post i ["moka"] [] ancestors "cycle fixture")
        Nothing -> error "bad thread-cycle fixture timestamp"
      cyclePosts =
        [ stored 1 [2],
          stored 2 [3],
          stored 3 [2],
          stored 7 [],
          stored 8 [7],
          stored 9 [9]
        ]
      threadSlices = slicePosts ByThread cyclePosts
      componentIds label = maybe [] (map frameId) (lookup label threadSlices)
  -- Removing cycle detection makes this witness non-terminating.
  sequence
    [ checkV verbosity "ANCESTRY: a two-post ancestry cycle keeps its child in one component" (componentIds "2" == [3, 2, 1]),
      checkV verbosity "ANCESTRY: ordinary ancestry still resolves to its root" (componentIds "7" == [8, 7]),
      checkV verbosity "ANCESTRY: a self-ancestor is its own root" (componentIds "9" == [9]),
      checkV verbosity "ANCESTRY: thread slicing accounts for every cyclic and ordinary post" (length threadSlices == 3)
    ]

flowWitnesses :: Verbosity -> IO [Bool]
flowWitnesses verbosity = do
  let check = checkV verbosity
      post = mk "standing by" "alice" 1
      sig = mk "fixed the bug" "bob" 2
      neither = mk "random thought" "carol" 3
      donePost = mk "DONE: src/Foo.hs" "bob" 4
      notDone = mk "DONE: nothing to report" "bob" 5
      pathNoDone = mk "edited src/Foo.hs" "bob" 6
      green = mk "🟢 all green" "kimi" 7
      notDeliv = mk "standing by" "kimi" 8
      bothRules = defaultRules {noiseRE = "fixed|bug", signalRE = "fixed|bug"}
      custom = defaultRules {noiseRE = "random thought"}
      custom2 = defaultRules {deliverableRE = "SHIPPED"}
  classificationChecks <-
    sequence
      [ check "FLOW-NOISE: idle status classified as noise" (classify defaultRules post == Noise),
        check "FLOW-SIGNAL: path-containing body classified as signal" (classify defaultRules sig == Signal),
        check "FLOW-NEUTRAL: unmatched body classified as neutral" (classify defaultRules neither == Neutral),
        check "FLOW-DONE: DONE + path is a done claim" (isDoneClaim donePost),
        check "FLOW-NOT-DONE: DONE without path is not a done claim" (not (isDoneClaim notDone)),
        check "FLOW-NO-DONE: path without DONE is not a done claim" (not (isDoneClaim pathNoDone)),
        check "FLOW-DELIVERABLE: green circle is a deliverable" (isDeliverable defaultRules green),
        check "FLOW-NOT-DELIVERABLE: idle status is not a deliverable" (not (isDeliverable defaultRules notDeliv)),
        check "FLOW-PRECEDENCE: signal beats noise when both match" (classify bothRules sig == Signal),
        check "FLOW-CUSTOM: custom noise rule reclassifies neutral post" (classify custom neither == Noise),
        check "FLOW-CUSTOM-DELIVERABLE: custom deliverable rule works" (isDeliverable custom2 (mk "SHIPPED it" "alice" 9))
      ]

  let posts = mkPosts
      s = computeStats defaultRules 1 "whole" posts
  statsChecks <-
    sequence
      [ check "STATS-SNR: signal=3, noise=3, snr=1" (statSignal s == 3 && statNoise s == 3 && statSNR s == Just 1),
        check "STATS-SNR': snr' = signal / (noise + neutral)" (statSNRPrime s == Just 0.75),
        check "STATS-DONE: one done claim in sample" (statDoneClaims s == 1),
        check "STATS-PPD: 7 posts / 1 deliverable = 7" (statPostsPerDeliverable s == Just 7),
        check "STATS-AGENTS: three distinct agents" (statAgents s == 3),
        check "STATS-REBUS: positive Re_bus for multi-agent slice" (statReBus s > 0)
      ]

  let whole = slicePosts WholeLog posts
      byAgent = slicePosts ByAgent posts
      aliceSlice = filter ((== "alice") . fst) byAgent
      windows = slicePosts (WindowMinutes 2) posts
  sliceChecks <-
    sequence
      [ check "SLICE-WHOLE: WholeLog returns one slice with all posts" $ case whole of
          [(_, ps)] -> length ps == 7
          _ -> False,
        check "SLICE-AGENT: ByAgent groups by from" (length byAgent == 3),
        check "SLICE-AGENT-COUNT: alice has 3 posts" $ case aliceSlice of
          [(_, ps)] -> length ps == 3
          _ -> False,
        check "SLICE-WINDOW: 2-minute windows partition posts" (sum (map (length . snd) windows) == 7),
        check "SLICE-WINDOW-ORDER: windows are in chronological order" (map fst windows == sort (map fst windows))
      ]
  partitionChecks <- forM [WholeLog, WindowMinutes 2, ByAgent, ByThread] $ \mode -> do
    let slices = slicePosts mode posts
        slicedIds = sort (concatMap (map frameId . snd) slices)
        sourceIds = sort (map frameId posts)
    check "SLICE-PARTITION: slicing conserves every post exactly once" (slicedIds == sourceIds)

  let historical = expectedHistorical
      historicalThreads = slicePosts ByThread historical
      threadIds label = maybe [] (sort . map frameId) (lookup label historicalThreads)
  historicalChecks <-
    sequence
      [ check "HISTORICAL-THREAD-ROOT: descendant follows its earliest present ancestor" (threadIds "2" == [2, 3, 4, 5, 6, 7, 8]),
        check "HISTORICAL-THREAD-UNRESOLVED: missing parent still forms a stable slice" (threadIds "91" == [101, 113]),
        check "HISTORICAL-CHANNEL-THREAD: channel ancestry is independent of channel name" (threadIds "284" == [284, 285])
      ]
  historicalPartitions <- forM [WholeLog, WindowMinutes 60, ByAgent, ByThread] $ \mode -> do
    let slices = slicePosts mode historical
        slicedIds = sort (concatMap (map frameId . snd) slices)
        sourceIds = sort (map frameId historical)
    check "HISTORICAL-PARTITION: historical slicing conserves every post exactly once" (slicedIds == sourceIds)

  let unbounded =
        Stats
          { statSlice = "unbounded",
            statPosts = 4,
            statAgents = 2,
            statDurationMinutes = 12.5,
            statPostsPerMinute = 0.32,
            statDamping = 2,
            statReBus = 1.28,
            statSignal = 3,
            statNoise = 0,
            statUnclassified = 1,
            statSNR = Nothing,
            statSNRPrime = Just 3,
            statDeliverables = 0,
            statDoneClaims = 2,
            statPostsPerDeliverable = Nothing,
            statTimeToQuiescenceMinutes = 9.75
          }
  renderChecks <-
    sequence
      [ check "RENDER-TEXT-GOLDEN: non-empty golden pins labels, unbounded SNR, and n/a posts/deliverable" (renderStats defaultRules [unbounded] == textGolden),
        check "RENDER-EMPTY: both renderers are defined on empty input" (renderStats defaultRules [] == emptyTextGolden && decodeJson (encodeUtf8 (renderStatsJson defaultRules [])) == Right emptyJson)
      ]
  jsonChecks <- case decodeJson (encodeUtf8 (renderStatsJson defaultRules [unbounded])) of
    Left err -> (: []) <$> check ("RENDER-JSON-DECODE: " <> err) False
    Right (JObject fields) -> do
      top <- check "RENDER-JSON-TOP: rule and slice field names" (map fst fields == ["rules", "slices"])
      rules <- case lookup "rules" fields of
        Just (JObject values) -> check "RENDER-JSON-RULES: rule field names and values" (values == [("noise", JString (noiseRE defaultRules)), ("signal", JString (signalRE defaultRules)), ("deliverable", JString (deliverableRE defaultRules))])
        _ -> check "RENDER-JSON-RULES: object" False
      slices <- case lookup "slices" fields of
        Just (JArray values) -> case V.toList values of
          [JObject slice] ->
            sequence
              [ check "RENDER-JSON-FIELDS: all statistic field names" (map fst slice == statFieldNames),
                check "RENDER-JSON-VALUES: numeric and string values" (all (fieldMatches slice) statFieldValues),
                check "RENDER-JSON-NULL: unbounded SNR and n/a posts/deliverable are null" (lookup "snr" slice == Just JNull && lookup "posts_per_deliverable" slice == Just JNull)
              ]
          _ -> (: []) <$> check "RENDER-JSON-SLICES: one slice object" False
        _ -> (: []) <$> check "RENDER-JSON-SLICES: array" False
      pure ([top, rules] <> slices)
    Right _ -> (: []) <$> check "RENDER-JSON-TOP: object" False
  pure (concat [classificationChecks, statsChecks, sliceChecks, partitionChecks, historicalChecks, historicalPartitions, renderChecks, jsonChecks])

statFieldNames :: [Text]
statFieldNames =
  [ "slice",
    "posts",
    "agents",
    "duration_minutes",
    "posts_per_minute",
    "damping_rules",
    "re_bus",
    "signal",
    "noise",
    "unclassified",
    "snr",
    "snr_prime",
    "deliverables",
    "done_claims",
    "posts_per_deliverable",
    "time_to_quiescence_minutes"
  ]

statFieldValues :: [(Text, Json)]
statFieldValues =
  [ ("slice", JString "unbounded"),
    ("posts", JNumber 4),
    ("agents", JNumber 2),
    ("duration_minutes", JNumber 12.5),
    ("posts_per_minute", JNumber (fromRational (toRational (0.32 :: Double)))),
    ("damping_rules", JNumber 2),
    ("re_bus", JNumber (fromRational (toRational (1.28 :: Double)))),
    ("signal", JNumber 3),
    ("noise", JNumber 0),
    ("unclassified", JNumber 1),
    ("snr_prime", JNumber 3),
    ("deliverables", JNumber 0),
    ("done_claims", JNumber 2),
    ("time_to_quiescence_minutes", JNumber 9.75)
  ]

fieldMatches :: [(Text, Json)] -> (Text, Json) -> Bool
fieldMatches fields (name, expected) = lookup name fields == Just expected

emptyJson :: Json
emptyJson = JObject [("rules", JObject [("noise", JString (noiseRE defaultRules)), ("signal", JString (signalRE defaultRules)), ("deliverable", JString (deliverableRE defaultRules))]), ("slices", JArray V.empty)]

textGolden :: Text
textGolden =
  T.unlines
    [ "bus-stats",
      "  noise regex:    " <> noiseRE defaultRules,
      "  signal regex:   " <> signalRE defaultRules,
      "  deliverable:    " <> deliverableRE defaultRules,
      "",
      "slice: unbounded",
      "  posts:               4",
      "  agents:              2",
      "  duration (min):      12.500",
      "  posts/min:           0.320",
      "  damping rules:       2",
      "  Re_bus:              1.280",
      "  signal:              3",
      "  noise:               0",
      "  unclassified:        1",
      "  SNR:                 -",
      "  SNR':                3.000",
      "  deliverables:        0",
      "  done claims:         2",
      "  posts/deliverable:   n/a",
      "  time to quiescence (min): 9.750",
      ""
    ]

emptyTextGolden :: Text
emptyTextGolden =
  T.unlines
    [ "bus-stats",
      "  noise regex:    " <> noiseRE defaultRules,
      "  signal regex:   " <> signalRE defaultRules,
      "  deliverable:    " <> deliverableRE defaultRules,
      ""
    ]

expectedHistorical :: [TimedPost]
expectedHistorical =
  [ (,) (time "2026-11-12T04:03:38") (Post 0 ["seat-a"] ["seat-b"] [] "ordinary historical note"),
    (,) (time "2026-11-12T04:05:20") (Post 1 ["seat-b"] ["seat-a"] [0] "standing by"),
    (,) (time "2026-11-12T04:09:45") (Post 2 ["seat-a"] ["seat-b"] [] "decided to keep the flow boundary"),
    (,) (time "2026-11-12T04:14:30") (Post 3 ["seat-b"] ["seat-a"] [2] "ack"),
    (,) (time "2026-11-12T04:32:21") (Post 4 ["seat-c"] ["seat-b"] [3] "DONE: src/Bus/Flow.hs"),
    (,) (time "2026-11-12T04:35:07") (Post 5 ["seat-c"] ["seat-b"] [4] "ordinary reply"),
    (,) (time "2026-11-12T04:37:20") (Post 6 ["seat-b"] ["seat-c"] [4] "🟢 extraction complete"),
    (,) (time "2026-11-12T04:40:18") (Post 7 ["seat-b"] ["seat-c"] [5] "waiting on the next task"),
    (,) (time "2026-11-12T04:44:54") (Post 8 ["seat-c"] ["seat-b"] [7] "fixed the historical decoder"),
    (,) (time "2026-11-12T06:53:39") (Post 101 ["seat-d"] ["seat-b", "seat-e"] [91] "ordinary multi-recipient note"),
    (,) (time "2026-11-12T06:57:10") (Post 113 ["seat-d"] ["seat-c", "seat-b", "seat-e"] [91] "🟢 multi-recipient delivery"),
    (,) (time "2026-11-14T01:35:21") (Post 282 ["channel-a"] [] [] "ping"),
    (,) (time "2026-11-14T01:36:32") (Post 284 ["channel-b"] [] [] "channel ordinary note"),
    (,) (time "2026-11-14T01:36:32") (Post 285 ["channel-a"] [] [284] "DONE: src/Free/Agent/Flow.hs")
  ]
  where
    time t = fromMaybe (error ("bad historical fixture time: " <> T.unpack t)) (parseTimeText t)
