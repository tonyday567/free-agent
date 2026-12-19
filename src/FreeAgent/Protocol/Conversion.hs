{-# LANGUAGE OverloadedStrings #-}

-- | Pure conversion between bus posts and backend events.
module FreeAgent.Protocol.Conversion
  ( BusConversion,
    busConversion,
    entryPosts,
    attemptStarted,
    convertEvent,
    convertOutput,
    convertOutcome,
    TerminalKind (..),
    AttemptStatus (..),
    attemptStatus,
    derivedReplies,
    withReplies,
    replyAudience,
    hermesPrompt,
    kimiPrompt,
    renderMail,
  )
where

import Circuit.Channel (Channel (..))
import Circuit.Post (OPost (..), Post (..))
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Backend (BackendEvent (..), BackendOutcome (..), BackendOutput (..), OutputChannel (..))
import FreeAgent.Bus (BPost, BusPost, OBusPost)
import Numeric.Natural (Natural)

-- | Postal prompt encoding and total backend-event conversion.
type BusConversion =
  Channel
    (,)
    (,)
    ()
    Text
    BackendEvent
    (Maybe BackendOutcome)
    (->)
    [BusPost]
    [OBusPost]

-- | Convert posts and events for one seat and its delivered input ancestry.
busConversion :: Text -> [Natural] -> BusConversion
busConversion agentName inputs =
  Channel
    (\((), posts) -> renderMail posts)
    (\event -> (eventOutcome event, convertEvent agentName inputs event))

eventOutcome :: BackendEvent -> Maybe BackendOutcome
eventOutcome = \case
  Output _ -> Nothing
  Settled outcome -> Just outcome

-- | Select posts from metadata-carrying log entries.
entryPosts :: [BPost meta] -> [BusPost]
entryPosts = fmap snd

-- | Durable evidence that the backend accepted an attempt for these inputs.
attemptStarted :: Text -> [Natural] -> OBusPost
attemptStarted agentName inputs = OPost [agentName] ["started"] (nub inputs) ""

-- | Preserve an event's authorship, topic, native text, and input ancestry.
convertEvent :: Text -> [Natural] -> BackendEvent -> [OBusPost]
convertEvent agentName inputs event =
  [OPost [agentName] [eventTopic event] (nub inputs) (eventText event)]

convertOutput :: Text -> [Natural] -> BackendOutput -> [OBusPost]
convertOutput agentName inputs = convertEvent agentName inputs . Output

convertOutcome :: Text -> [Natural] -> BackendOutcome -> [OBusPost]
convertOutcome agentName inputs = convertEvent agentName inputs . Settled

eventTopic :: BackendEvent -> Text
eventTopic = \case
  Output output -> outputTopic (outputChannel output)
  Settled outcome -> outcomeTopic outcome

eventText :: BackendEvent -> Text
eventText = \case
  Output output -> outputText output
  Settled outcome -> outcomeText outcome

outcomeText :: BackendOutcome -> Text
outcomeText = \case
  Completed _ -> ""
  Detached why _ -> why
  Cancelled _ -> ""
  Failed kind why _ -> T.pack (show kind) <> ": " <> why
  Stale why _ -> why
  Exhausted why _ -> why
  Interrupted why _ -> why
  Ceiling why _ -> why
  Unavailable why -> why

outputTopic :: OutputChannel -> Text
outputTopic = \case
  ReplyOutput -> "reply"
  ThoughtOutput -> "thought"
  DeltaOutput -> "delta"
  UsageOutput -> "usage"
  StdoutOutput -> "stdout"
  StderrOutput -> "stderr"
  RawOutput -> "raw"

outcomeTopic :: BackendOutcome -> Text
outcomeTopic = terminalTopic . terminalKind

terminalTopic :: TerminalKind -> Text
terminalTopic = \case
  CompletedTerminal -> "completed"
  DetachedTerminal -> "detached"
  CancelledTerminal -> "cancelled"
  FailedTerminal -> "failed"
  StaleTerminal -> "stale"
  ExhaustedTerminal -> "exhausted"
  InterruptedTerminal -> "interrupted"
  CeilingTerminal -> "ceiling"
  UnavailableTerminal -> "unavailable"

terminalKind :: BackendOutcome -> TerminalKind
terminalKind = \case
  Completed _ -> CompletedTerminal
  Detached _ _ -> DetachedTerminal
  Cancelled _ -> CancelledTerminal
  Failed {} -> FailedTerminal
  Stale {} -> StaleTerminal
  Exhausted {} -> ExhaustedTerminal
  Interrupted {} -> InterruptedTerminal
  Ceiling {} -> CeilingTerminal
  Unavailable _ -> UnavailableTerminal

data TerminalKind
  = CompletedTerminal
  | DetachedTerminal
  | CancelledTerminal
  | FailedTerminal
  | StaleTerminal
  | ExhaustedTerminal
  | InterruptedTerminal
  | CeilingTerminal
  | UnavailableTerminal
  deriving (Eq, Show)

data AttemptStatus
  = AttemptUnstarted
  | AttemptActive (Maybe BusPost)
  | AttemptDetached BusPost
  | AttemptTerminal TerminalKind BusPost
  deriving (Eq, Show)

-- | Read the latest attempt event without inspecting payload prose or replies.
attemptStatus :: Text -> [Natural] -> [BusPost] -> AttemptStatus
attemptStatus agentName inputs = foldl advance AttemptUnstarted . filter relevant
  where
    relevant p =
      agentName `elem` from p
        && nub (edge p) == nub inputs
        && isEvent p

    advance status p = case eventKind p of
      Just StartedEvent -> AttemptActive Nothing
      Just OutputEvent -> AttemptActive (Just p)
      Just (TerminalEvent DetachedTerminal) -> AttemptDetached p
      Just (TerminalEvent kind) -> AttemptTerminal kind p
      Nothing -> status

data EventKind = StartedEvent | OutputEvent | TerminalEvent TerminalKind
  deriving (Eq, Show)

isEvent :: BusPost -> Bool
isEvent = isJust . eventKind

eventKind :: BusPost -> Maybe EventKind
eventKind p = case to p of
  ["started"] -> Just StartedEvent
  ["completed"] -> Just (TerminalEvent CompletedTerminal)
  ["detached"] -> Just (TerminalEvent DetachedTerminal)
  ["cancelled"] -> Just (TerminalEvent CancelledTerminal)
  ["failed"] -> Just (TerminalEvent FailedTerminal)
  ["stale"] -> Just (TerminalEvent StaleTerminal)
  ["exhausted"] -> Just (TerminalEvent ExhaustedTerminal)
  ["interrupted"] -> Just (TerminalEvent InterruptedTerminal)
  ["ceiling"] -> Just (TerminalEvent CeilingTerminal)
  ["unavailable"] -> Just (TerminalEvent UnavailableTerminal)
  [topic]
    | topic `elem` ["reply", "thought", "delta", "usage", "stdout", "stderr", "raw"] -> Just OutputEvent
  _ -> Nothing

-- | Add one @assembled@-topic projection for each contiguous native reply run.
withReplies :: [Text] -> [OBusPost] -> [OBusPost]
withReplies audience posts = posts <> derivedReplies audience posts

-- | Assemble reply runs without replacing or reordering their native events.
derivedReplies :: [Text] -> [OBusPost] -> [OBusPost]
derivedReplies audience = fmap assemble . replyRuns
  where
    assemble (OPost authors _ edges text :| rest) =
      OPost authors (nub ("assembled" : audience)) edges (T.concat (text : [chunk | OPost _ _ _ chunk <- rest]))

replyRuns :: [OBusPost] -> [NonEmpty OBusPost]
replyRuns [] = []
replyRuns (p : rest)
  | isReply p =
      let (run, remaining) = span isReply rest
       in (p :| run) : replyRuns remaining
  | otherwise = replyRuns rest

isReply :: OBusPost -> Bool
isReply (OPost _ ["reply"] _ _) = True
isReply _ = False

-- | Reply to every input author and destination except the responding seat.
replyAudience :: Text -> [BusPost] -> [Text]
replyAudience agentName parents =
  nub [name | p <- parents, name <- from p <> to p, name /= agentName]

-- | The default Hermes seat's complete prompt framing.
hermesPrompt :: Text -> [BusPost] -> Text
hermesPrompt agentName posts =
  "Your name on the free-agent bus is "
    <> agentName
    <> ".\n\n"
    <> "\n\nUser messages:\n"
    <> renderMail posts

-- | The Kimi CLI seat's prompt framing.
kimiPrompt :: [BusPost] -> Text
kimiPrompt posts = "\n\nUser messages:\n" <> renderMail posts

-- | Render the ordinary multi-post backend prompt.
renderMail :: [BusPost] -> Text
renderMail = T.intercalate "\n\n" . map (post . decoratePost)

decoratePost :: BusPost -> BusPost
decoratePost (Post authors routes identity edges content) =
  Post authors routes identity edges decorated
  where
    decorated = "[post " <> T.pack (show identity) <> "] " <> T.intercalate "," authors <> ": " <> content
