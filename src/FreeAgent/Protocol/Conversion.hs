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
    hermesPrompt,
    kimiPrompt,
    renderMail,
  )
where

import Circuit.Channel (Channel (..))
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Backend (BackendEvent (..), BackendOutcome (..), BackendOutput (..), OutputChannel (..))
import FreeAgent.Bus (BPost, BusPost, OBusPost)
import Bus.Post (Post (..), unStamped)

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
busConversion :: Text -> [Int] -> BusConversion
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
attemptStarted :: Text -> [Int] -> OBusPost
attemptStarted agentName inputs = unStamped [agentName] ["started"] (nub inputs) ""

-- | Preserve an event's authorship, topic, native text, and input ancestry.
convertEvent :: Text -> [Int] -> BackendEvent -> [OBusPost]
convertEvent agentName inputs event =
  [unStamped [agentName] [eventTopic event] (nub inputs) (eventText event)]

convertOutput :: Text -> [Int] -> BackendOutput -> [OBusPost]
convertOutput agentName inputs = convertEvent agentName inputs . Output

convertOutcome :: Text -> [Int] -> BackendOutcome -> [OBusPost]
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
  ToolOutput -> "tool"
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
attemptStatus :: Text -> [Int] -> [BusPost] -> AttemptStatus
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

-- | Add one @assembled@ observation for each contiguous native reply run.
-- The projection is evidence only: it is addressed to the @assembled@ topic,
-- never to a live seat or to the authors and destinations of its inputs.
withReplies :: [OBusPost] -> [OBusPost]
withReplies posts = posts <> derivedReplies posts

-- | Assemble reply runs without replacing or reordering their native events.
derivedReplies :: [OBusPost] -> [OBusPost]
derivedReplies = fmap assemble . replyRuns
  where
    assemble (Post authors _ _ edges text :| rest) =
      unStamped authors ["assembled"] edges (T.concat (text : [chunk | Post _ _ _ _ chunk <- rest]))

replyRuns :: [OBusPost] -> [NonEmpty OBusPost]
replyRuns [] = []
replyRuns (p : rest)
  | isReply p =
      let (run, remaining) = span isReply rest
       in (p :| run) : replyRuns remaining
  | otherwise = replyRuns rest

isReply :: OBusPost -> Bool
isReply (Post _ ["reply"] _ _ _) = True
isReply _ = False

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

-- | Prefix a stored post's body with its stamp and authors for a prompt. The
-- post is stamped, so the node is rendered as its bare number.
decoratePost :: BusPost -> BusPost
decoratePost (Post authors routes identity edges content) =
  Post authors routes identity edges decorated
  where
    decorated = "[post " <> maybe "?" (T.pack . show) identity <> "] " <> T.intercalate "," authors <> ": " <> content
