{-# LANGUAGE OverloadedStrings #-}

-- | The red stop button: stop every live seat under a bus root, cancel its
-- in-flight batch, and leave a marker that blocks relaunch until cleared.
module FreeAgent.Cli.Stop
  ( StopReport (..),
    stopMarkerPath,
    stopBus,
    resumeBus,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Step (..))
import Circuit.Post (OPost (..), Post (..), node)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (foldM, forM_)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Clock (getCurrentTime)
import FreeAgent.Bus (stamperPosts)
import FreeAgent.Bus.Log (commitPost, loadLog)
import FreeAgent.Bus.State
  ( BusState (..),
    decodeBusState,
    defaultBusState,
    modifyBusState,
    readCursorAll,
    writeCursor,
    writeTransaction,
  )
import FreeAgent.Protocol.Heartbeat (Heartbeat (..), readHeartbeat, readRetirement, writeRetirement)
import Numeric.Natural (Natural)
import System.Directory (doesFileExist, makeAbsolute, removeFile)
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError, isPermissionError)
import System.Posix.Signals (nullSignal, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (CPid)
import System.Timeout (timeout)

data StopReport = StopReport
  { stoppedSeats :: [Text],
    cancelledPosts :: [Natural],
    stopMarker :: FilePath
  }
  deriving (Eq, Show)

stopMarkerPath :: FilePath -> FilePath
stopMarkerPath root = root </> "stopped"

-- | Write the marker, terminate the selected seats and their process groups
-- (TERM then KILL), publish a cancelled event for each in-flight batch, advance
-- the stopped seats past it, and retire them. The initial state read takes no
-- lock so a stuck state lock cannot block the button.
stopBus :: FilePath -> Maybe Text -> IO (Either Text StopReport)
stopBus root mname = do
  rootAbs <- makeAbsolute root
  now <- getCurrentTime
  marked <- try @IOException $ TIO.writeFile (stopMarkerPath rootAbs) ("stopped at " <> T.pack (show now) <> "\n")
  case marked of
    Left err -> pure (Left ("could not write " <> T.pack (stopMarkerPath rootAbs) <> ": " <> T.pack (show err)))
    Right () -> stopMarkedBus rootAbs mname

stopMarkedBus :: FilePath -> Maybe Text -> IO (Either Text StopReport)
stopMarkedBus rootAbs mname = do
  busResult <- readStateNoLock rootAbs
  case busResult of
    Left why -> pure (Left why)
    Right bus -> do
      let candidates = case mname of
            Just n -> [n]
            Nothing -> Map.keys (busPids bus)
      stopped <- liveSeats bus candidates
      forM_ stopped (terminateSeat bus)
      committed <- loadLog rootAbs
      let posts = map snd (stamperPosts committed)
          inFlights name =
            let cursor = readCursorAll bus name
                subscriptions = Map.findWithDefault (Set.singleton name) name (busAgents bus)
             in [ node p
                | p <- posts,
                  node p >= cursor,
                  name `notElem` from p,
                  any (`elem` Set.toList subscriptions) (to p)
                ]
          nextCursor name = case inFlights name of
            [] -> readCursorAll bus name
            ids -> maximum ids + 1
      (_, evidenceIds) <-
        foldM
          ( \(logState, ids) name ->
              case inFlights name of
                [] -> pure (logState, ids)
                inFlight -> do
                  let open = OPost [name] ["cancelled"] (dedupe inFlight) ""
                  (nextLog, stored) <- runK (step (commitPost rootAbs)) (logState, open)
                  pure (nextLog, ids <> [node (snd stored)])
          )
          (committed, [])
          stopped
      let update busState =
            foldr
              ( \name ->
                  writeRetirement name
                    . ( if null (inFlights name)
                          then id
                          else writeTransaction name (nextCursor name) . writeCursor name (nextCursor name)
                      )
              )
              busState
              stopped
      saved <- timeout 5_000_000 (modifyBusState rootAbs update)
      pure $ case saved of
        Nothing -> Left "stop: seats killed and marker written, but state update timed out on the state lock"
        Just (Left why) -> Left ("stop: seats killed and marker written, but state update failed: " <> why)
        Just (Right ()) ->
          Right
            StopReport
              { stoppedSeats = stopped,
                cancelledPosts = evidenceIds,
                stopMarker = stopMarkerPath rootAbs
              }

-- | Clear the stop marker. A later explicit launch resumes the bus.
resumeBus :: FilePath -> IO (Either Text ())
resumeBus root = do
  rootAbs <- makeAbsolute root
  let marker = stopMarkerPath rootAbs
  exists <- doesFileExist marker
  if not exists
    then pure (Right ())
    else do
      removed <- try @IOException (removeFile marker)
      pure $ case removed of
        Left err -> Left ("could not remove " <> T.pack marker <> ": " <> T.pack (show err))
        Right () -> Right ()

dedupe :: [Natural] -> [Natural]
dedupe = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

readStateNoLock :: FilePath -> IO (Either Text BusState)
readStateNoLock root = do
  let path = root </> "state.json"
  exists <- doesFileExist path
  if not exists
    then pure (Right defaultBusState)
    else do
      content <- try @IOException (TIO.readFile path)
      pure $ case content of
        Left err -> Left ("could not read " <> T.pack path <> ": " <> T.pack (show err))
        Right raw -> decodeBusState raw

liveSeats :: BusState -> [Text] -> IO [Text]
liveSeats bus names = do
  checks <- traverse isLive names
  pure [name | (name, True) <- zip names checks]
  where
    isLive name
      | readRetirement bus name = pure False
      | otherwise = do
          heartbeat <- readHeartbeat bus name
          pure $ case heartbeat of
            Just hb | heartbeatAlive hb == Just True -> True
            _ -> False

terminateSeat :: BusState -> Text -> IO ()
terminateSeat bus name = case Map.lookup name (busPids bus) of
  Nothing -> pure ()
  Just pid -> do
    sendTERM pid
    threadDelay 200_000
    alive <- pidAlive pid
    whenTrue alive (sendKILL pid)
  where
    whenTrue flag action = if flag then action else pure ()

sendTERM :: CPid -> IO ()
sendTERM pid = do
  _ <- try @IOException (signalProcess sigTERM (negatePid pid))
  _ <- try @IOException (signalProcess sigTERM pid)
  pure ()

sendKILL :: CPid -> IO ()
sendKILL pid = do
  _ <- try @IOException (signalProcess sigKILL (negatePid pid))
  _ <- try @IOException (signalProcess sigKILL pid)
  pure ()

negatePid :: CPid -> CPid
negatePid pid = fromIntegral (negate (fromIntegral pid :: Integer))

pidAlive :: CPid -> IO Bool
pidAlive pid = do
  result <- try @IOException (signalProcess nullSignal pid)
  pure $ case result of
    Right () -> True
    Left err
      | isDoesNotExistError err -> False
      | isPermissionError err -> True
      | otherwise -> False
