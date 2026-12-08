{-# LANGUAGE OverloadedStrings #-}

-- | Pure conversion between bus posts and backend events.
module FreeAgent.Protocol.Conversion
  ( BusConversion,
    busConversion,
    entryPosts,
    convertOutput,
    renderMail,
  )
where

import Circuit.Channel (Channel (..))
import Circuit.Post (OPost (..), Post (..))
import Circuit.Post.Bus (BPost, BusPost, OBusPost)
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Backend (BackendEvent (..), BackendOutcome, BackendOutput (..))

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

-- | Convert posts and events for one seat.
busConversion :: Text -> BusConversion
busConversion agentName =
  Channel
    (\((), posts) -> renderMail posts)
    ( \case
        Output output -> (Nothing, convertOutput agentName output)
        Settled outcome -> (Just outcome, [])
    )

-- | Select posts from metadata-carrying log entries.
entryPosts :: [BPost meta] -> [BusPost]
entryPosts = fmap snd

-- | Preserve the current policy of publishing every output channel as one post.
convertOutput :: Text -> BackendOutput -> [OBusPost]
convertOutput agentName output = [OPost [agentName] [] [] (outputText output)]

-- | Render the ordinary multi-post backend prompt.
renderMail :: [BusPost] -> Text
renderMail = T.intercalate "\n\n" . map (post . decoratePost)

decoratePost :: BusPost -> BusPost
decoratePost (Post authors routes identity edges content) =
  Post authors routes identity edges decorated
  where
    decorated = "[post " <> T.pack (show identity) <> "] " <> T.intercalate "," authors <> ": " <> content
