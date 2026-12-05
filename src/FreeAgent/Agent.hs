-- | Agents as circuit bodies, with effectful steps and pure meetings.
module FreeAgent.Agent
  ( Name,
    Agent,
    PostAgent,
    MeetingAgent,
    actionAgent,
    circuitStep,
    circuitAgent,
    runAgent,
    runPosts,
    tape,
    meeting,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Body, Channel (Channel), Step (..), bodyAsStep)
import Circuit.Post
import Data.Text (Text)
import FreeAgent.Post.Name (Name)
import Numeric.Natural (Natural)

-- | A body with explicit state and interface.
type Agent arr s i o = Body (,) (,) s s arr i o

-- | An effectful agent consuming posts and producing constructors awaiting stamps.
type PostAgent s = Agent (K IO) s (Post Natural [] Name Text) [PendingPost Natural [] Name Text]

-- | A roster of pure postal agents.
type MeetingAgent a = [(Name, Agent (->) [Post Natural [] Name a] (Post Natural [] Name a) [PendingPost Natural [] Name a])]

-- | Lift an effectful action into a body that retains its latest input.
actionAgent :: (i -> IO o) -> Agent (K IO) i i o
actionAgent action =
  Channel
    (K (pure . snd))
    (K (\input -> (input,) <$> action input))

-- | Apply an effect to one post body and construct an author-directed reply.
-- The reply remains pending until the runner supplies its commit stamp.
circuitStep ::
  Name ->
  (Text -> IO Text) ->
  Step (,) (,) () () (K IO) (Post Natural [] Name Text) (PendingPost Natural [] Name Text)
circuitStep name action =
  Step $ K $ \((), input) -> do
    response <- action (post input)
    pure ((), \newStamp -> replyFrom newStamp [name] input response)

-- | Store the pending reply in commit and expose it through emit.
circuitAgent :: Name -> (Text -> IO Text) -> PostAgent [PendingPost Natural [] Name Text]
circuitAgent name action =
  Channel
    ( K $ \(_, input) -> do
        (_, pending) <- runK (step (circuitStep name action)) ((), input)
        pure [pending]
    )
    (K (\pending -> pure (pending, pending)))

-- | Run one commit/emit step.
runAgent :: Agent (K IO) s i o -> (s, i) -> IO (s, o)
runAgent agent = runK (step (bodyAsStep agent))

-- | Run one body step per input and assign consecutive stamps after the newest
-- input. An empty input batch has no output.
runPosts :: s -> PostAgent s -> [Post Natural [] Name Text] -> IO [Post Natural [] Name Text]
runPosts _ _ [] = pure []
runPosts initial agent inputs = go initial (succ (maximum (map stamp inputs))) inputs
  where
    go _ _ [] = pure []
    go state next (input : rest) = do
      (state', pending) <- runAgent agent (state, input)
      let outputs = zipWith (\newStamp make -> make newStamp) [next ..] pending
          next' = next + fromIntegral (length pending)
      (outputs <>) <$> go state' next' rest

-- | A pure body that conses each input onto its history before observing it.
tape :: ([i] -> o) -> Agent (->) [i] i o
tape f = Channel (\(history, input) -> input : history) (\history -> (history, f history))

data MeetingState a = MeetingState
  { meetingHistory :: [Post Natural [] Name a],
    meetingInbox :: [Post Natural [] Name a]
  }

-- | Stream an oldest-first meeting log. Generated posts appear in roster and
-- emission order; the stream ends when every inbox is empty.
meeting :: MeetingAgent a -> [Post Natural [] Name a] -> [Post Natural [] Name a]
meeting roster seed = seed <> drain (initialStates seed) (nextStamp seed)
  where
    initialStates posts =
      [ (name, MeetingState [] (filter (\p -> deliversTo p [name]) posts))
      | (name, _) <- roster
      ]

    nextStamp [] = 0
    nextStamp posts = succ (maximum (map stamp posts))

    drain states next
      | all (null . meetingInbox . snd) states = []
      | otherwise =
          let (states', next', outputs) = meetingRound states next [] roster
           in outputs <> drain states' next'

    meetingRound states next outputs [] = (states, next, outputs)
    meetingRound states next outputs ((name, agent) : rest) =
      case lookup name states of
        Just (MeetingState {meetingHistory = history, meetingInbox = input : inbox}) ->
          let (history', pending) = step (bodyAsStep agent) (history, input)
              emitted = zipWith (\newStamp make -> make newStamp) [next ..] pending
              next' = next + fromIntegral (length pending)
              states' = foldl' deliver (replaceState name (MeetingState history' inbox) states) emitted
           in meetingRound states' next' (outputs <> emitted) rest
        _ -> meetingRound states next outputs rest

    replaceState name state = map (\(n, s) -> if n == name then (n, state) else (n, s))

    deliver states output =
      map
        ( \(name, state) ->
            if deliversTo output [name]
              then (name, state {meetingInbox = meetingInbox state <> [output]})
              else (name, state)
        )
        states
