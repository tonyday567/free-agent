{-# LANGUAGE OverloadedStrings #-}

-- | Seat-only commands left after the board CLI moved to "Bus.Cli".
-- Retirement and process liveness read FREE_AGENT_PATH; mail evidence comes
-- from the board under BUS_PATH. The old @free-agent bus@ spelling only
-- forwards to the standalone executable.
module FreeAgent.Cli.Bus
  ( Depth (..),
    SeatCircle (..),
    busForward,
    runRetire,
    runStatus,
    seatCircle,
    threadComponents,
  )
where

import Bus.Cli (Depth (..))
import Bus.Log (BPost', deliversTo, encodeRow, readLogStrict)
import Bus.Post (Post (..))
import Bus.State
  ( BoardState (..),
    loadBoardState,
    readCursorMaybe,
  )
import Bus.Thread (threadComponents)
import Control.Monad (unless)
import Data.List (sortOn)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import FreeAgent.Cli.Config (resolveSeatRoots)
import FreeAgent.Protocol.Heartbeat (Heartbeat (..), readHeartbeat, readRetirement, writeRetirement)
import FreeAgent.SeatState (SeatState (..), loadSeatState, modifySeatState)
import System.Directory (doesFileExist)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (stderr)

-- | The one-generation deprecation alias: @free-agent bus …@ forwards to the
-- standalone @bus@ executable.
busForward :: [String] -> Maybe [String]
busForward ("bus" : rest) = Just rest
busForward _ = Nothing

runRetire :: FilePath -> Text -> IO ()
runRetire root name = do
  (boardRoot, seatRoot) <- resolveSeatRoots root
  requireBus boardRoot
  result <- modifySeatState seatRoot (writeRetirement name)
  either failText pure result
  TIO.putStrLn ("⚫ " <> name <> " retired on " <> T.pack seatRoot)

requireBus :: FilePath -> IO ()
requireBus root = do
  exists <- doesFileExist (root </> "log.jsonl")
  unless exists $ do
    TIO.putStrLn $
      "🔴 "
        <> T.pack root
        <> " — no log.jsonl; not a bus. Set BUS_PATH (or FREE_AGENT_BUS_ROOT for one generation), FREE_AGENT_PATH for seat state, or use --root."
    exitFailure

failText :: Text -> IO a
failText why = TIO.hPutStrLn stderr ("🔴 " <> why) >> exitFailure

data SeatCircle = CircleLive | CircleCrashed | CircleRetired | CircleNonFab
  deriving (Eq, Ord, Show, Enum, Bounded)

circleGlyph :: SeatCircle -> Text
circleGlyph = \case
  CircleLive -> "🟣"
  CircleCrashed -> "🔴"
  CircleRetired -> "⚫"
  CircleNonFab -> "⚪"

seatCircle :: Bool -> Maybe Heartbeat -> SeatCircle
seatCircle retired _ | retired = CircleRetired
seatCircle _ Nothing = CircleNonFab
seatCircle _ (Just (Heartbeat _ alive)) = case alive of
  Just True -> CircleLive
  Just False -> CircleCrashed
  Nothing -> CircleNonFab

data StatusRow = StatusRow
  { statusName :: Text,
    statusCircle :: SeatCircle,
    statusUnread :: Int,
    statusCursor :: Maybe Int,
    statusHeartbeat :: Maybe Heartbeat,
    statusRetired :: Bool,
    statusLast :: Maybe BPost'
  }

data StatusSnapshot = StatusSnapshot
  { snapshotLast :: Maybe BPost',
    snapshotRows :: [StatusRow]
  }

-- | Read seat facts and board mail without advancing either state's cursor.
readStatus :: FilePath -> BoardState -> SeatState -> IO StatusSnapshot
readStatus root board seats = do
  requireBus root
  posts <- readLogStrict (root </> "log.jsonl")
  let stateNames =
        Map.keys (seatPids seats)
          ++ Set.toList (seatRetirements seats)
          ++ Map.keys (boardCursors board)
          ++ Map.keys (boardAgents board)
  rows <- traverse (statusRow posts) ((Set.toList . Set.fromList) (stateNames ++ participants posts))
  pure
    StatusSnapshot
      { snapshotLast = listToMaybe (sortOn (Down . node . snd) posts),
        snapshotRows = rows
      }
  where
    statusRow posts n = do
      let mcursor = readCursorMaybe board n
          retired = readRetirement seats n
      mhb <- readHeartbeat seats n
      let mailCursor = fromMaybe 0 mcursor
          unread = length [() | s <- posts, maybe False (>= mailCursor) (node (snd s)), deliversTo (snd s) [n]]
      pure
        StatusRow
          { statusName = n,
            statusCircle = seatCircle retired mhb,
            statusUnread = unread,
            statusCursor = mcursor,
            statusHeartbeat = mhb,
            statusRetired = retired,
            statusLast = lastFor n posts
          }

    lastFor n posts =
      listToMaybe $
        sortOn (Down . node . snd) $
          [s | s <- posts, n `elem` from (snd s) || n `elem` to (snd s)]

    participants posts =
      (Set.toList . Set.fromList)
        (concatMap (from . snd) posts ++ concatMap (to . snd) posts)

renderStatus :: Depth -> StatusSnapshot -> Text
renderStatus (Depth d) snapshot =
  T.intercalate "\n" (statusHeader (snapshotLast snapshot) rows : body) <> "\n"
  where
    rows = snapshotRows snapshot
    body
      | d <= 0 = []
      | otherwise = concatMap (renderStatusRow d) rows

statusHeader :: Maybe BPost' -> [StatusRow] -> Text
statusHeader mlast rows =
  T.intercalate " " (counts <> ["| " <> lastText])
  where
    counts =
      [ circleGlyph c <> " " <> T.pack (show (length members))
      | c <- [minBound .. maxBound],
        let members = filter ((== c) . statusCircle) rows,
        not (null members)
      ]
    lastText = case mlast of
      Nothing -> "last —"
      Just s -> "last [#" <> maybe "?" (T.pack . show) (node (snd s)) <> "]"

renderStatusRow :: Int -> StatusRow -> [Text]
renderStatusRow d row =
  (circleGlyph (statusCircle row) <> " " <> statusLine row) : (if d >= 2 then statusEvidence row else [])
  where
    statusLine row' =
      statusName row'
        <> " ("
        <> T.pack (show (statusUnread row'))
        <> ") "
        <> maybe "no posts" (\s -> "post [#" <> maybe "?" (T.pack . show) (node (snd s)) <> "]") (statusLast row')

statusEvidence :: StatusRow -> [Text]
statusEvidence row =
  maybe [] heartbeatEvidence (statusHeartbeat row)
    <> ["    retired: yes" | statusRetired row]
    <> ["    cursor: " <> maybe "—" (T.pack . show) (statusCursor row)]
    <> maybe [] (\s -> ["    log: " <> encodeRow s]) (statusLast row)
  where
    heartbeatEvidence (Heartbeat pid alive) =
      ["    pid: " <> T.pack (show pid) <> " " <> liveness]
      where
        liveness = case alive of
          Just True -> "live"
          Just False -> "gone"
          Nothing -> "unknown"

runStatus :: FilePath -> Depth -> IO ()
runStatus root depth = do
  (boardRoot, seatRoot) <- resolveSeatRoots root
  board <- loadBoardState boardRoot >>= either failText pure
  seats <- loadSeatState seatRoot >>= either failText pure
  snapshot <- readStatus boardRoot board seats
  TIO.putStr (renderStatus depth snapshot)
