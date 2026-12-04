{-# LANGUAGE OverloadedStrings #-}

-- | Generic query-to-agent adapters.
--
-- Turns any @Text -> IO Text@ boundary into an input-seeded 'Agent' that
-- consumes addressed posts and emits constructors awaiting commit stamps.
module Free.Agent.Query
  ( sessionPrompt,
    replyPosts,
    synthesisPosts,
    queryBody,
    queryBodyWith,
    synthBody,
    echoBody,
  )
where

import Circuit.Post
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Free.Agent.Agent (Agent, Pending, ioAgent)

-- | Session assembly for the opaque seat: payloads, oldest-first, one per line.
sessionPrompt :: [Post [] Text Text] -> Text
sessionPrompt = T.intercalate "\n" . map (post . stamped)

-- | Build a reply constructor from a cleaned agent response. The parent is
-- the last input; its authors and routes supply the audience, excluding the
-- replier. Empty responses and inputs produce no output.
replyPosts :: Text -> [Post [] Text Text] -> Text -> [Pending Text Text]
replyPosts who ins reply =
  case (reverse ins, T.strip reply) of
    (_, r) | T.null r -> []
    ([], _) -> []
    (lastIn : _, r) -> [\newStamp -> replyTo newStamp [who] lastIn r]

-- | Build one synthesis constructor citing every input's stamp.
synthesisPosts :: Text -> [Post [] Text Text] -> Text -> [Pending Text Text]
synthesisPosts who ins reply =
  case (ins, T.strip reply) of
    (_, r) | T.null r -> []
    ([], _) -> []
    (_, r) ->
      let audience = filter (/= who) (Set.toList (Set.fromList (concatMap (\p -> let a = addressed (stamped p) in from a <> to a) ins)))
       in [\newStamp -> Stamped newStamp (PostF (Addressed [who] audience) (Addressed [] (map stamp ins)) r)]

-- | Opaque evaluate seat. Commits collect the independent input posts; the
-- first emit runs the query once and returns its reply beside 'Done'.
queryBody :: Text -> (Text -> IO Text) -> IO (Agent [Post [] Text Text])
queryBody who = queryBodyWith replyPosts who

-- | Opaque synthesis seat: the reply cites every supplied input as provenance.
synthBody :: Text -> (Text -> IO Text) -> IO (Agent [Post [] Text Text])
synthBody who = queryBodyWith synthesisPosts who

-- | 'queryBody' parameterised on the response-constructor builder.
queryBodyWith ::
  (Text -> [Post [] Text Text] -> Text -> [Pending Text Text]) ->
  Text ->
  (Text -> IO Text) ->
  IO (Agent [Post [] Text Text])
queryBodyWith posts who query =
  pure $ ioAgent $ \ins -> do
    if null ins
      then pure []
      else do
        reply <- query (sessionPrompt ins)
        pure (posts who ins reply)

-- | Mock seat: reply payload is the session prompt.
echoBody :: Text -> IO (Agent [Post [] Text Text])
echoBody who = queryBody who pure
