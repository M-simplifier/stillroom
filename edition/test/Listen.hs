module Main (main) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (Exception, IOException, throwIO, try)
import Control.Monad (replicateM_, unless, void)
import Data.List (stripPrefix)
import Data.Maybe (listToMaybe)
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
    [instruments, ambient] -> do
      bookmark <- checkPlayback instruments ambient
      checkRestart instruments ambient bookmark
      checkCleanup instruments ambient
      missing <- try (Listening.withListening instruments (ambient </> "missing.wav") 0 dusk (const (pure ())))
      case missing of
        Left (_ :: IOException) -> pure ()
        Right () -> fail "Missing ambience reached the listening action."
      putStrLn "Score playback, rest and resume, saved position, missing audio, and exception cleanup passed."
    _ -> fail "Usage: listen-check INSTRUMENT_DIRECTORY AMBIENCE.wav"

dusk :: (Float, Float, Float)
dusk = (0.35, 0, 0.5)

rain :: (Float, Float, Float)
rain = (0.65, 1, 0.72)

checkPlayback :: FilePath -> FilePath -> IO Integer
checkPlayback instruments ambient =
  Listening.withListening instruments ambient origin dusk $ \listening -> do
    prepared <- Listening.musicFrame listening
    check "Preparing the score leaves the bookmark at its original frame" (prepared == origin)
    Listening.setMix listening 0 0 dusk
    _ <- await listening "first score packet" $ \health ->
      field "status" health == Just "AudioRunning" && integer "musicFrame" health > origin

    Listening.setMix listening 0 0.8 rain
    opened <- await listening "environment starts" ((> 0) . integer "ambienceFrame")
    replicateM_ 72 $ do
      Listening.setMix listening 0 0 dusk
      Listening.setMix listening 0 0.8 rain
    toggled <- Listening.audioHealth listening
    check "Rapid window changes keep the score clock" (integer "musicFrame" toggled >= integer "musicFrame" opened)
    check "The session stays muted" (field "musicGain" toggled == Just "0.0" && field "ambienceGain" toggled == Just "0.0")

    Listening.setMix listening 0 0 dusk
    threadDelay 100000
    held <- Listening.audioHealth listening
    threadDelay 100000
    heldLater <- Listening.audioHealth listening
    check "A closed window holds the environment cursor" $
      field "ambience" heldLater == Just "paused" && integer "ambienceFrame" heldLater == integer "ambienceFrame" held
    check "The score plays with the window closed" (integer "musicFrame" heldLater > integer "musicFrame" held)

    Listening.setMix listening 0 0.8 rain
    void $ await listening "environment resumes from its cursor" $ \health ->
      field "ambience" health == Just "playing" && integer "ambienceFrame" health > integer "ambienceFrame" heldLater
    let mixedBeyondPrefill = origin + 48000
    later <- await listening "continuous score after the initial queue" ((> mixedBeyondPrefill) . integer "musicFrame")
    check "WASAPI submitted packets with no score starvation" $
      integer "packets" later > 0 && field "starved" later == Just "0" && field "supplier" later == Just "running"
    putStrLn later
    Listening.musicFrame listening
  where
    -- Start past the 32-bit boundary, partway through an audio block.
    origin = 4294967311

checkRestart :: FilePath -> FilePath -> Integer -> IO ()
checkRestart instruments ambient bookmark = do
  threadDelay 130000
  Listening.withListening instruments ambient bookmark rain $ \listening -> do
    resumed <- Listening.musicFrame listening
    check "Restart opens at exactly the supplied bookmark" (resumed == bookmark)
    threadDelay 55000
    preparing <- Listening.musicFrame listening
    check "The bookmark holds until the first mix" (preparing == bookmark)
    Listening.setMix listening 0 0 rain
    void $ await listening "score advances from its saved frame" ((> bookmark) . integer "musicFrame")

checkCleanup :: FilePath -> FilePath -> IO ()
checkCleanup instruments ambient = do
  created <- newEmptyMVar
  ended <- try $ Listening.withListening instruments ambient 0 dusk $ \listening -> do
    Listening.setMix listening 0 0 dusk
    putMVar created listening
    throwIO ExitTest :: IO ()
  check "The continuation's exception is preserved" (ended == Left ExitTest)
  session <- takeMVar created
  closed <- Listening.audioHealth session
  playing <- Listening.isPlaying session
  check "The device and supplier both close on exception" $
    field "status" closed == Just "AudioClosed" && field "supplier" closed == Just "stopped" && not playing
  Listening.withListening instruments ambient 0 dusk $ \listening -> do
    Listening.setMix listening 0 0 dusk
    void $ await listening "device reopens after exception" ((> 0) . integer "musicFrame")

await :: Listening.Listening -> String -> (String -> Bool) -> IO String
await listening label predicate = do
  found <- timeout 3000000 poll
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

integer :: String -> String -> Integer
integer key health = maybe 0 id (field key health >>= readMaybe)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
