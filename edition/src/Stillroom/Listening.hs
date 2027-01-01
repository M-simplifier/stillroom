module Stillroom.Listening
  ( Listening
  , withListening
  , setMix
  , musicFrame
  , isPlaying
  , audioHealth
  ) where

import Control.Concurrent
  ( MVar, forkIOWithUnmask, killThread, modifyMVarMasked_, newEmptyMVar, newMVar
  , putMVar, readMVar, threadDelay, tryReadMVar, withMVar
  )
import Control.Exception
  ( AsyncException (ThreadKilled), SomeException, bracket, catch
  , displayException, fromException, throwIO, try
  )
import Control.Monad (unless, void, when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word64)
import GameIO.Audio qualified as Audio
import GameIO.Audio.Score (StereoSample (..), renderStereo)
import Stillroom.Score qualified as Score

data Listening = Listening
  { device :: !Audio.Audio
  , musicVoice :: !Audio.Voice
  , musicOrigin :: !Integer
  , ambienceClip :: !Audio.PCM
  , playback :: !(MVar Playback)
  , targetMood :: !(IORef Mood)
  , supplierFinished :: !(MVar (Either SomeException ()))
  }

data Playback = Playback
  { started :: !Bool
  , ambience :: !Ambience
  , volume :: !Float
  , opening :: !Float
  }

data Ambience = Unopened | Playing !Audio.Voice | Closing !Audio.Voice !Word64 | Paused !Audio.Voice

data Mood = Mood !Float !Float !Float deriving (Eq)

data Supply = Supply !Integer !Mood

-- | Load the instruments and prepare the next frames at the saved position.
-- The first setMix starts the score, including when master volume is zero.
withListening :: FilePath -> FilePath -> Integer -> (Float, Float, Float) -> (Listening -> IO a) -> IO a
withListening instrumentPath ambiencePath resumeFrame initialMood action = do
  bank <- Score.loadBank instrumentPath
  environment <- Audio.loadWav ambiencePath
  Audio.withAudio Audio.defaultAudioConfig $ \audio -> do
    let origin = max 0 resumeFrame
        mood = unitMood initialMood
    queue <- Audio.openStream audio Score.sampleRate Audio.Stereo (8 * blockFrames)
    let voice = Audio.streamVoice queue
    Audio.setVoiceGain voice 0
    desired <- newIORef mood
    buffered <- fillStream bank queue origin desired (Supply origin mood)
    state <- newMVar (Playback False Unopened 0 0)
    finished <- newEmptyMVar
    let listening = Listening audio voice origin environment state desired finished
    bracket
      (forkIOWithUnmask $ \unmask ->
        try (unmask (supplyAudio listening bank queue buffered)) >>= putMVar finished)
      (\worker -> killThread worker >> void (readMVar finished))
      (const (action listening))

blockFrames :: Int
blockFrames = 2048

fillStream :: Score.Bank -> Audio.AudioStream -> Integer -> IORef Mood -> Supply -> IO Supply
fillStream bank queue origin desired initial = do
  available <- Audio.streamWritableFrames queue
  fill available initial
  where
    fill remaining current@(Supply start from)
      | remaining < blockFrames = pure current
      | otherwise = do
          to <- readIORef desired
          block <- renderStereo Score.sampleRate blockFrames (musicBlock bank origin start from to)
          written <- Audio.writeStream queue block
          unless (written == blockFrames) (ioError (userError "Score audio queue refused a block."))
          fill (remaining - written) (Supply (start + fromIntegral written) to)

supplyAudio :: Listening -> Score.Bank -> Audio.AudioStream -> Supply -> IO ()
supplyAudio listening bank queue = feed
  where
    feed current = do
      threadDelay 20000
      finishAmbiencePause listening
      fillStream bank queue (musicOrigin listening) (targetMood listening) current >>= feed

musicBlock :: Score.Bank -> Integer -> Integer -> Mood -> Mood -> Int -> StereoSample
musicBlock bank origin start from to = fade
  where
    before = Score.passage bank (moodValues from) start blockFrames
    after = Score.passage bank (moodValues to) start blockFrames
    blend
      | from == to = before
      | otherwise = \i ->
          let t = fromIntegral i / fromIntegral (blockFrames - 1)
          in interpolate (ease t) (before i) (after i)
    fadeFrames = max 2 (div (36 * Score.sampleRate) 1000)
    elapsed = start - origin
    fade
      | elapsed >= fromIntegral fadeFrames = blend
      | otherwise = \i ->
          let t = min 1 (fromIntegral (fromInteger elapsed + i) / fromIntegral (fadeFrames - 1))
          in scale (ease t) (blend i)

ease :: Float -> Float
ease t = t * t * (3 - 2 * t)

interpolate :: Float -> StereoSample -> StereoSample -> StereoSample
interpolate t (StereoSample left right) (StereoSample nextLeft nextRight) =
  StereoSample (left * (1 - t) + nextLeft * t) (right * (1 - t) + nextRight * t)

scale :: Float -> StereoSample -> StereoSample
scale gain (StereoSample left right) = StereoSample (left * gain) (right * gain)

unit :: Float -> Float
unit value
  | isNaN value = 0
  | otherwise = max 0 (min 1 value)

unitMood :: (Float, Float, Float) -> Mood
unitMood (night, rain, green) = Mood (unit night) (unit rain) (unit green)

moodValues :: Mood -> (Float, Float, Float)
moodValues (Mood night rain green) = (night, rain, green)

-- | Master volume, window opening, and the night, rain and green amounts.
-- Closing the window fades and holds the environment while the score continues.
setMix :: Listening -> Float -> Float -> (Float, Float, Float) -> IO ()
setMix listening requestedVolume requestedOpening requestedMood = ignoreClosedEndpoint $
  modifyMVarMasked_ (playback listening) $ \state -> do
    writeIORef (targetMood listening) mood
    if started state && master == volume state && open == opening state
      then pure state
      else do
        when (master /= volume state) $
          if started state then rampGain voice master else Audio.setVoiceGain voice master
        environment <- mixAmbience listening master open (ambience state)
        unless (started state) (Audio.resumeVoice voice)
        pure (Playback True environment master open)
  where
    master = unit requestedVolume
    open = unit requestedOpening
    !mood = unitMood requestedMood
    voice = musicVoice listening

mixAmbience :: Listening -> Float -> Float -> Ambience -> IO Ambience
mixAmbience listening master open environment = case environment of
  Unopened | open > 0 -> do
    options <- either throwIO pure (Audio.voiceOptions Audio.Loop 0 0)
    voice <- Audio.playSound (device listening) (ambienceClip listening) options
    Playing voice <$ rampGain voice gain
  Playing voice | open == 0 -> do
    rampGain voice 0
    packets <- Audio.submittedPackets <$> Audio.readAudioStats (device listening)
    -- Allow one packet already mixing an older gain command to commit.
    pure (Closing voice (packets + 2))
  Playing voice -> environment <$ rampGain voice gain
  Closing voice _ | open > 0 -> Playing voice <$ rampGain voice gain
  Paused voice | open > 0 -> do
    rampGain voice gain
    Audio.resumeVoice voice
    pure (Playing voice)
  _ -> pure environment
  where
    gain = master * open

rampGain :: Audio.Voice -> Float -> IO ()
rampGain voice gain = Audio.rampVoiceGain voice gain (div Score.sampleRate 40)

finishAmbiencePause :: Listening -> IO ()
finishAmbiencePause listening = ignoreClosedEndpoint $
  modifyMVarMasked_ (playback listening) $ \state -> case ambience state of
    Closing voice readyAfter -> do
      packets <- Audio.submittedPackets <$> Audio.readAudioStats (device listening)
      heard <- Audio.readVoice voice
      if packets >= readyAfter && Audio.voiceGain heard == 0
        then state {ambience = Paused voice} <$ Audio.pauseVoice voice
        else pure state
    _ -> pure state

ignoreClosedEndpoint :: IO () -> IO ()
ignoreClosedEndpoint action = catch action $ \issue -> case issue of
  Audio.AudioNotRunning -> pure ()
  Audio.VoiceInactive -> pure ()
  other -> throwIO other

-- | The next score frame after those mixed into device output packets.
musicFrame :: Listening -> IO Integer
musicFrame listening = mixedScoreFrame listening <$> Audio.readVoice (musicVoice listening)

mixedScoreFrame :: Listening -> Audio.VoiceSnapshot -> Integer
mixedScoreFrame listening heard = musicOrigin listening + fromIntegral (Audio.voiceSourceFrame heard)

isPlaying :: Listening -> IO Bool
isPlaying listening = do
  outcome <- tryReadMVar (supplierFinished listening)
  stats <- Audio.readAudioStats (device listening)
  pure $ case (outcome, Audio.audioStatus stats) of
    (Nothing, Audio.AudioRunning) -> True
    (Nothing, Audio.AudioRecovering _) -> True
    _ -> False

audioHealth :: Listening -> IO String
audioHealth listening = withMVar (playback listening) $ \state -> do
  stats <- Audio.readAudioStats (device listening)
  heard <- Audio.readVoice (musicVoice listening)
  environment <- case ambience state of
    Unopened -> pure ["ambience=off"]
    Playing voice -> ambienceHealth "playing" voice
    Closing voice _ -> ambienceHealth "closing" voice
    Paused voice -> ambienceHealth "paused" voice
  supplier <- tryReadMVar (supplierFinished listening)
  pure $ unwords $
    [ "status=" ++ show (Audio.audioStatus stats)
    , "packets=" ++ show (Audio.submittedPackets stats)
    , "starved=" ++ show (Audio.streamStarvedFrames stats)
    , "musicFrame=" ++ show (mixedScoreFrame listening heard)
    , "musicGain=" ++ show (Audio.voiceGain heard)
    ] ++ environment ++ [supplierHealth supplier]
  where
    ambienceHealth label voice = do
      heard <- Audio.readVoice voice
      pure
        [ "ambience=" ++ label
        , "ambienceFrame=" ++ show (Audio.voiceSourceFrame heard)
        , "ambienceGain=" ++ show (Audio.voiceGain heard)
        ]
    supplierHealth Nothing = "supplier=running"
    supplierHealth (Just (Right ())) = "supplier=stopped"
    supplierHealth (Just (Left issue))
      | Just ThreadKilled <- fromException issue = "supplier=stopped"
      | otherwise = "supplier=" ++ show (displayException issue)
