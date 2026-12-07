-- | Pure bus state. Names are addresses, including topics; agents are
-- identities with subscriptions. Codecs and persistence belong to runners.
module FreeAgent.Protocol.BusState
  ( BusState (..),
    RefreshPolicy (..),
    defaultBusState,

    -- * Names and agents
    registerNames,
    registerAgent,

    -- * Refresh policy
    readRefreshPolicy,
    writeRefreshPolicy,
    writeRefreshOverride,
    clearRefreshOverride,

    -- * Cursors and completed turns
    readCursor,
    readCursorAll,
    readCursorMaybe,
    writeCursor,
    readTransaction,
    writeTransaction,
    recoverTransaction,

    -- * Active batches
    readActiveBatch,
    claimActiveBatch,
    clearActiveBatch,
    recoverCommittedActive,
  )
where

import Data.Foldable (toList)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Numeric.Natural (Natural)
import System.Posix.Types (CPid)

data RefreshPolicy = RefreshPolicy
  { policyTokens :: Int,
    policyPreReboot :: Maybe Text,
    policyPostReboot :: Maybe Text
  }
  deriving (Eq, Show)

data BusState = BusState
  { busNames :: Set Text,
    busAgents :: Map Text (Set Text),
    busCursors :: Map Text Natural,
    busTransactions :: Map Text Natural,
    busPids :: Map Text CPid,
    busRetirements :: Set Text,
    busActiveBatches :: Map Text [Natural],
    busRefreshDefault :: Maybe RefreshPolicy,
    busRefreshOverrides :: Map Text (Maybe RefreshPolicy)
  }
  deriving (Eq, Show)

defaultBusState :: BusState
defaultBusState = BusState Set.empty Map.empty Map.empty Map.empty Map.empty Set.empty Map.empty Nothing Map.empty

registerNames :: (Foldable f) => f Text -> BusState -> BusState
registerNames names state = state {busNames = Set.union (Set.fromList (toList names)) (busNames state)}

registerAgent :: Text -> Set Text -> BusState -> BusState
registerAgent agent subscriptions state =
  (registerNames subscriptions state)
    { busAgents = Map.insert agent subscriptions (busAgents state)
    }

readRefreshPolicy :: Text -> BusState -> Maybe RefreshPolicy
readRefreshPolicy name state = fromMaybe (busRefreshDefault state) (Map.lookup name (busRefreshOverrides state))

writeRefreshPolicy :: Maybe RefreshPolicy -> BusState -> BusState
writeRefreshPolicy policy state = state {busRefreshDefault = policy}

writeRefreshOverride :: Text -> Maybe RefreshPolicy -> BusState -> BusState
writeRefreshOverride name policy state = state {busRefreshOverrides = Map.insert name policy (busRefreshOverrides state)}

clearRefreshOverride :: Text -> BusState -> BusState
clearRefreshOverride name state = state {busRefreshOverrides = Map.delete name (busRefreshOverrides state)}

readCursor :: Natural -> BusState -> Text -> Natural
readCursor tip state name = fromMaybe tip (readCursorMaybe state name)

readCursorAll :: BusState -> Text -> Natural
readCursorAll state = fromMaybe 0 . readCursorMaybe state

readCursorMaybe :: BusState -> Text -> Maybe Natural
readCursorMaybe state name = Map.lookup name (busCursors state)

writeCursor :: Text -> Natural -> BusState -> BusState
writeCursor name pid state = state {busCursors = Map.insert name pid (busCursors state)}

readTransaction :: BusState -> Text -> Maybe Natural
readTransaction state name = Map.lookup name (busTransactions state)

writeTransaction :: Text -> Natural -> BusState -> BusState
writeTransaction name pid state = state {busTransactions = Map.insert name pid (busTransactions state)}

recoverTransaction :: Maybe Natural -> Maybe Natural -> Maybe Natural
recoverTransaction completed current = do
  pid <- completed
  case current of
    Nothing -> Just pid
    Just cursor
      | pid > cursor -> Just pid
      | otherwise -> Nothing

readActiveBatch :: BusState -> Text -> Maybe [Natural]
readActiveBatch state name = Map.lookup name (busActiveBatches state)

claimActiveBatch :: Text -> [Natural] -> BusState -> (Bool, BusState)
claimActiveBatch name batchIds state
  | Map.member name (busActiveBatches state) = (False, state)
  | otherwise = (True, state {busActiveBatches = Map.insert name batchIds (busActiveBatches state)})

clearActiveBatch :: Text -> BusState -> BusState
clearActiveBatch name state = state {busActiveBatches = Map.delete name (busActiveBatches state)}

recoverCommittedActive :: Text -> BusState -> BusState
recoverCommittedActive name state =
  case (readTransaction state name, readActiveBatch state name) of
    (Just nextCursor, Just activeIds)
      | all (< nextCursor) activeIds -> clearActiveBatch name state
    _ -> state
