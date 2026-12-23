-- | Agents as circuit bodies, with effectful steps and pure meetings.
module FreeAgent.Agent
  ( Agent,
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
import Circuit.Channel (Body, Channel (Channel), Step (..), fuse)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import FreeAgent.Bus (BusPost, OBusPost, deliversTo)
import Bus.Post (Post (..), replyFrom, stamp)

-- | A body with explicit state and interface.
type Agent arr s i o = Body (,) (,) s s arr i o

-- | An effectful agent consuming posts and producing open replies.
type PostAgent s = Agent (K IO) s BusPost [OBusPost]

-- | A roster of pure postal agents.
type MeetingAgent a = [(Text, Agent (->) [Post Int [] Text a] (Post Int [] Text a) [Post Int [] Text a])]

-- | Lift an effectful action into a body that retains its latest input.
actionAgent :: (i -> IO o) -> Agent (K IO) i i o
actionAgent action =
  Channel
    (K (pure . snd))
    (K (\input -> (input,) <$> action input))

-- | Apply an effect to one post body and construct an open author-directed reply.
circuitStep ::
  Text ->
  (Text -> IO Text) ->
  Step (,) (,) () () (K IO) BusPost OBusPost
circuitStep name action =
  Step $ K $ \((), input) -> do
    response <- action (post input)
    pure ((), replyFrom [name] input response)

-- | Store the open reply in commit and expose it through emit.
circuitAgent :: Text -> (Text -> IO Text) -> PostAgent [OBusPost]
circuitAgent name action =
  Channel
    ( K $ \(_, input) -> do
        (_, pending) <- runK (step (circuitStep name action)) ((), input)
        pure [pending]
    )
    (K (\pending -> pure (pending, pending)))

-- | Run one commit/emit step.
runAgent :: Agent (K IO) s i o -> (s, i) -> IO (s, o)
runAgent agent = runK (step (fuse agent))

-- | Run one body step per input and assign consecutive stamps after the newest
-- input. An empty input batch has no output.
runPosts :: s -> PostAgent s -> [BusPost] -> IO [BusPost]
runPosts _ _ [] = pure []
runPosts initial agent inputs = go initial (succ (newestStamp inputs)) inputs
  where
    go _ _ [] = pure []
    go state n (input : rest) = do
      (state', open) <- runAgent agent (state, input)
      let outputs = zipWith stamp [n ..] open
          next' = n + length open
      (outputs <>) <$> go state' next' rest

-- | The newest stamp in a batch; a batch of stored posts always carries one.
newestStamp :: [Post Int [] Text a] -> Int
newestStamp posts = maximum (0 : mapMaybe node posts)

-- | A pure body that conses each input onto its history before observing it.
tape :: ([i] -> o) -> Agent (->) [i] i o
tape f = Channel (\(history, input) -> input : history) (\history -> (history, f history))

data MeetingState a = MeetingState
  { meetingHistory :: [Post Int [] Text a],
    meetingInbox :: [Post Int [] Text a]
  }

-- | Stream an oldest-first meeting log. Generated posts appear in roster and
-- emission order; the stream ends when every inbox is empty.
meeting :: MeetingAgent a -> [Post Int [] Text a] -> [Post Int [] Text a]
meeting roster seed = seed <> drain (initialStates seed) (nextInputStamp seed)
  where
    initialStates posts =
      [ (name, MeetingState [] (filter (\p -> deliversTo p [name]) posts))
      | (name, _) <- roster
      ]

    nextInputStamp [] = 0
    nextInputStamp posts = succ (newestStamp posts)

    drain states next
      | all (null . meetingInbox . snd) states = []
      | otherwise =
          let (states', next', outputs) = meetingRound states next [] roster
           in outputs <> drain states' next'

    meetingRound states next outputs [] = (states, next, outputs)
    meetingRound states next outputs ((name, agent) : rest) =
      case lookup name states of
        Just (MeetingState {meetingHistory = history, meetingInbox = input : inbox}) ->
          let (history', open) = step (fuse agent) (history, input)
              emitted = zipWith stamp [next ..] open
              next' = next + length open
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
