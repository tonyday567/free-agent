-- | Batch-committed agents and the pure meeting witness.
--
-- An 'Agent' receives stamped posts through its commit channel and emits
-- constructors awaiting stamps independently. 'runAgent' is the one-shot
-- interpreter; 'Free.Agent.Bus' supplies the persistent file-log runner.
module Free.Agent.Agent
  ( Name,
    Pending,
    Agent,
    AgentChannel (..),
    Lifecycle (..),
    ioAgent,
    drainAgent,
    runAgent,
    PureAgent,
    tape,
    cellToAgent,
    loop,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Body, Channel (Channel), Moore)
import Circuit.Post
import Circuit.Traced (trace)
import Control.Monad (foldM)
import Data.Map qualified as Map
import Data.Text (Text)

-- | A seat or addressee name on the bus.
type Name = Text

-- | A post constructor awaiting its commit stamp.
type Pending name p = Stamp -> Post [] name p

-- | A batch-committed, independently-emitting agent.
type Agent s = (K IO (Post [] Text Text) (AgentChannel s), Body (,) (,) (AgentChannel s) (AgentChannel s) (K IO) (Post [] Text Text) [Pending Text Text])

-- | Client state and lifecycle in the same value.
data AgentChannel s = AgentChannel
  { agentState :: s,
    agentLifecycle :: Lifecycle
  }
  deriving (Show, Eq)

-- | Why an agent stopped.
data Lifecycle
  = Continue
  | Done
  deriving (Show, Eq)

-- | Drain ordered emissions through the first 'Done'. The final emission is
-- always performed, even when the incoming channel already reports 'Done'.
drainAgent :: Agent s -> AgentChannel s -> IO (AgentChannel s, [Pending Text Text])
drainAgent (_, Channel _ emit') = go
  where
    go channel = do
      (channel', posts) <- runK emit' channel
      case agentLifecycle channel' of
        Done -> pure (channel', posts)
        Continue -> fmap (posts <>) <$> go channel'

-- | Initialise from the first post, commit every later post independently,
-- then drain emissions through 'Done'. Outputs receive consecutive stamps
-- after the newest input. An empty input batch has no birth event or output.
runAgent :: Agent s -> [Post [] Text Text] -> IO [Post [] Text Text]
runAgent _ [] = pure []
runAgent agent@(birth, Channel commit' _) (first : rest) = do
  born <- runK birth first
  committed <- foldM (curry (runK commit')) born rest
  (_, pending) <- drainAgent agent committed
  let next = succ (maximum (map stamp (first : rest)))
  pure (zipWith (\newStamp make -> make newStamp) [next ..] pending)

-- | A one-delivery agent from a batched IO action. The first emit returns
-- the action's post constructors beside 'Done'.
ioAgent :: ([Post [] Text Text] -> IO [Pending Text Text]) -> Agent [Post [] Text Text]
ioAgent action =
  ( K (\post_ -> pure (AgentChannel [post_] Continue)),
    Channel
      (K (\(AgentChannel pending _, post_) -> pure (AgentChannel (pending <> [post_]) Continue)))
      ( K $ \(AgentChannel pending _) -> do
          posts <- action pending
          pure (AgentChannel [] Done, posts)
      )
  )

-- | A pure monomial agent used by the meeting witness.
type PureAgent s a b = Body (,) (,) s s (->) a b

-- | A history agent: cons each input and observe a function of the history.
tape :: ([i] -> o) -> Moore (,) [i] (->) i o
tape f = Channel (\(hist, i) -> i : hist) (\hist -> ((), f hist))

-- | Adapt a Moore cell into a pure agent over the same state.
cellToAgent :: Moore (,) s (->) a b -> PureAgent s a b
cellToAgent (Channel k e) = Channel k (\s -> (s, snd (e s)))

-- Internal pure-meeting state. Only 'loop' exposes the scheduler; its result
-- is pattern-matched opaquely by the Q7 witness.
data AgentState a = AgentState
  { asCarrier :: [Post [] Name a],
    asPending :: [Post [] Name a]
  }
  deriving (Show, Eq)

data Derivation a = Derivation
  { dAgent :: Name,
    dInput :: Post [] Name a,
    dOutputs :: [Post [] Name a],
    dChildren :: [Derivation a]
  }
  deriving (Show, Eq)

seedAgentState :: [Name] -> [Post [] Name a] -> AgentState a
seedAgentState subs lg =
  AgentState [] [p | p <- reverse lg, deliversTo p subs]

turnAs ::
  Name ->
  PureAgent [Post [] Name a] (Post [] Name a) [Pending Name a] ->
  AgentState a ->
  [Post [] Name a] ->
  [Post [] Name a] ->
  (AgentState a, [Post [] Name a], Maybe (Derivation a))
turnAs _ _ st lg [] = (st, lg, Nothing)
turnAs who sys st lg (p : rest) =
  let (pending, seen') = run1 sys (asCarrier st) p
      next = case lg of
        [] -> 0
        newest : _ -> succ (stamp newest)
      outputs = zipWith (\newStamp make -> make newStamp) [next ..] pending
      lg' = reverse outputs <> lg
   in (AgentState seen' rest, lg', Just (Derivation who p outputs []))

hasPending :: AgentState a -> Bool
hasPending = not . null . asPending

type RosterEntry a = (Name, [Name], PureAgent [Post [] Name a] (Post [] Name a) [Pending Name a])

-- | Round-robin turns over a newest-first log until no agent has pending
-- deliveries. Output constructors are stamped as they enter that log.
loop ::
  [(Name, PureAgent [Post [] Name a] (Post [] Name a) [Pending Name a])] ->
  [Post [] Name a] ->
  ([(Name, AgentState a)], [Post [] Name a], [Derivation a])
loop roster = loopSubs [(n, [n], a) | (n, a) <- roster]

loopSubs ::
  [RosterEntry a] ->
  [Post [] Name a] ->
  ([(Name, AgentState a)], [Post [] Name a], [Derivation a])
loopSubs roster log0 = loopWithSubs roster [(n, seedAgentState subs log0) | (n, subs, _) <- roster] log0

loopWithSubs ::
  [RosterEntry a] ->
  [(Name, AgentState a)] ->
  [Post [] Name a] ->
  ([(Name, AgentState a)], [Post [] Name a], [Derivation a])
loopWithSubs roster states0 log0 = trace body ()
  where
    bundle0 = (states0, log0, [])
    body (Right ()) =
      if any (hasPending . snd) states0
        then Left bundle0
        else Right bundle0
    body (Left bundle) =
      let bundle' = meetingPass roster bundle
       in if any (hasPending . snd) (fst3 bundle')
            then Left bundle'
            else Right bundle'
    fst3 (x, _, _) = x

meetingPass ::
  [RosterEntry a] ->
  ([(Name, AgentState a)], [Post [] Name a], [Derivation a]) ->
  ([(Name, AgentState a)], [Post [] Name a], [Derivation a])
meetingPass roster (states, lg, derivs) = foldl' meetingStep (states, lg, derivs) roster
  where
    subMap = Map.fromList [(n, subs) | (n, subs, _) <- roster]

    meetingStep (st, l, ds) (name, _subs, agent) =
      case lookup name st of
        Nothing -> (st, l, ds)
        Just sti
          | hasPending sti ->
              let (st', l', md) = turnAs name agent sti l (asPending sti)
                  newPosts = maybe [] dOutputs md
                  st'' = foldl' routePost (updateState name st' st) newPosts
                  ds' = maybe ds (\d -> ds ++ [d]) md
               in (st'', l', ds')
          | otherwise -> (st, l, ds)

    updateState name st' = map (\(n, s) -> if n == name then (n, st') else (n, s))

    routePost states' p =
      map
        ( \(n, st) ->
            if deliversTo p (Map.findWithDefault [n] n subMap)
              then (n, st {asPending = asPending st <> [p]})
              else (n, st)
        )
        states'

run1 :: PureAgent s i o -> s -> i -> (o, s)
run1 (Channel k e) s i =
  let (s', o) = e (k (s, i))
   in (o, s')
