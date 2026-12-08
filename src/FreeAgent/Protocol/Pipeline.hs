-- | Pure postal/backend pipelines over explicit log and session state.
module FreeAgent.Protocol.Pipeline
  ( PurePipeline (..),
    runPureTurn,
  )
where

import Circuit.Channel (commit, emit)
import Circuit.Post (closePost, node)
import Circuit.Post.Bus (BPost, OBusPost)
import Data.Text (Text)
import FreeAgent.Backend (BackendAgent, BackendOutcome, SendError)
import FreeAgent.Protocol.Conversion (busConversion, entryPosts)

-- | A pure log beside the backend session used to interpret it.
data PurePipeline meta session = PurePipeline
  { pipelineLog :: [BPost meta],
    pipelineSession :: session
  }
  deriving (Eq, Show)

-- | Run one scripted backend turn, appending converted output to the pure log.
runPureTurn ::
  Text ->
  meta ->
  BackendAgent (->) session ->
  PurePipeline meta session ->
  [BPost meta] ->
  Either SendError (PurePipeline meta session, BackendOutcome)
runPureTurn agentName metadata backend initial inputs = do
  session <- commit backend (pipelineSession initial, prompt)
  pure (drain (initial {pipelineSession = session}))
  where
    conversion = busConversion agentName
    prompt = commit conversion ((), entryPosts inputs)

    drain state =
      let (session, event) = emit backend (pipelineSession state)
          (outcome, open) = emit conversion event
          next = appendOutput metadata (state {pipelineSession = session}) open
       in case outcome of
            Nothing -> drain next
            Just result -> (next, result)

appendOutput :: meta -> PurePipeline meta session -> [OBusPost] -> PurePipeline meta session
appendOutput metadata state open =
  state {pipelineLog = pipelineLog state <> zipWith close [nextNode ..] open}
  where
    nextNode = case map (node . snd) (pipelineLog state) of
      [] -> 0
      identities -> succ (maximum identities)
    close identity = (metadata,) . closePost identity
