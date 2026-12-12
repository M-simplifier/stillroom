module Main (main) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (Exception, IOException, throwIO, try)
import Control.Monad (replicateM_, unless, void)
import Data.List (stripPrefix)
import Data.Maybe (listToMaybe)
import GameIO.Audio qualified as Audio
import Stillroom.Listening qualified as Listening
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Text.Read (readMaybe)

data ExitTest = ExitTest deriving (Eq, Show)
instance Exception ExitTest

main :: IO ()
main = do
  args <- getArgs
  case args of
    [ambient, first, second] -> do
      let paths = [first, second]
      firstSource <- Audio.loadWavSource first
      secondSource <- Audio.loadWavSource second
      checkPlayback paths ambient firstSource secondSource
      checkCleanup paths ambient
      missing <- try (Listening.withListening [first </> "missing.wav"] ambient (const (pure ())))
      case missing of
        Left (_ :: IOException) -> pure ()
        Right () -> fail "Missing album file reached the listening action."
      putStrLn "Playback, window changes, skipping, missing audio, and exception cleanup passed."
    _ -> fail "Usage: listen-check AMBIENCE.wav FIRST.wav SECOND.wav"

checkPlayback :: [FilePath] -> FilePath -> Audio.PCMSource -> Audio.PCMSource -> IO ()
checkPlayback paths ambient first second = Listening.withListening paths ambient $ \listening -> do
  started <- Listening.pieceIndex listening
  check "The album opens at its first piece" (started == 0)
  _ <- await listening "first piece" 3000000 $ \health ->
    field "status" health == Just "AudioRunning" && integer "musicFrame" health > 0
  Listening.setMix listening 0 0.8
  open <- await listening "environment starts" 3000000 ((> 0) . integer "ambienceFrame")
  replicateM_ 72 $ do
    Listening.setMix listening 0 0
    Listening.setMix listening 0 0.8
  toggled <- Listening.audioHealth listening
  check "Rapid window changes keep the album clock" (integer "musicFrame" toggled >= integer "musicFrame" open)
  check "The session stays muted" (field "musicGain" toggled == Just "0.0" && field "ambienceGain" toggled == Just "0.0")

  Listening.setMix listening 0 0
  threadDelay 100000
  held <- Listening.audioHealth listening
  threadDelay 100000
  heldLater <- Listening.audioHealth listening
  check "A closed window holds the environment cursor" $
    field "ambience" heldLater == Just "paused" && integer "ambienceFrame" heldLater == integer "ambienceFrame" held
  check "The album plays with the window closed" (integer "musicFrame" heldLater > integer "musicFrame" held)
  Listening.setMix listening 0 0.8
  void $ await listening "environment resumes from its cursor" 3000000 $ \health ->
    field "ambience" health == Just "playing" && integer "ambienceFrame" health > integer "ambienceFrame" heldLater

  let firstEnd = Audio.sourceFrames first
      albumEnd = firstEnd + Audio.sourceFrames second
  following <- await listening "automatic second piece" (deadline first) $ \health ->
    integer "piece" health == 1 && integer "musicFrame" health > firstEnd
  check "The second piece advances past its opening" (integer "pieceFrame" following > 0)
  _ <- await listening "automatic wrap" (deadline second) $ \health ->
    integer "piece" health == 0 && integer "musicFrame" health > albumEnd
  Listening.nextPiece listening
  _ <- await listening "manual next" 3000000 $ \health ->
    integer "piece" health == 1 && integer "pieceFrame" health > 0
  Listening.nextPiece listening
  skipped <- await listening "manual wrap" 3000000 $ \health ->
    integer "piece" health == 0 && integer "pieceFrame" health > 0
  check "WASAPI submitted packets with no PCM starvation" $
    integer "packets" skipped > 0 && field "starved" skipped == Just "0"
  putStrLn skipped
  where
    deadline recording = 3000000 + ceiling (1000000 * duration)
      where
        duration = fromIntegral (Audio.sourceFrames recording) / fromIntegral (Audio.sourceSampleRate recording) :: Double

checkCleanup :: [FilePath] -> FilePath -> IO ()
checkCleanup paths ambient = do
  created <- newEmptyMVar
  ended <- try $ Listening.withListening paths ambient $ \listening -> do
    putMVar created listening
    throwIO ExitTest :: IO ()
  check "The continuation's exception is preserved" (ended == Left ExitTest)
  closed <- takeMVar created >>= Listening.audioHealth
  check "The device and supplier both close on exception" $
    field "status" closed == Just "AudioClosed" && field "supplier" closed == Just "stopped"
  Listening.withListening paths ambient $ \listening ->
    void $ await listening "device reopens after exception" 3000000 ((> 0) . integer "musicFrame")

await :: Listening.Listening -> String -> Int -> (String -> Bool) -> IO String
await listening label limit predicate = do
  found <- timeout limit poll
  case found of
    Just health -> pure health
    Nothing -> do
      health <- Listening.audioHealth listening
      fail ("Timed out waiting for " ++ label ++ " (" ++ health ++ ")")
  where
    poll = do
      health <- Listening.audioHealth listening
      if predicate health then pure health else threadDelay 10000 >> poll

field :: String -> String -> Maybe String
field key health = listToMaybe [value | word <- words health, Just value <- [stripPrefix (key ++ "=") word]]

integer :: String -> String -> Int
integer key health = maybe 0 id (field key health >>= readMaybe)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
