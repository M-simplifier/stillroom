module Stillroom.Listening
  ( Listening
  , withListening
  , setMix
  , nextPiece
  , pieceIndex
  , isPlaying
  , audioHealth
  ) where

import Control.Concurrent
  ( MVar, forkFinally, killThread, modifyMVarMasked_, newEmptyMVar, newMVar
  , putMVar, readMVar, threadDelay, tryReadMVar, withMVar
  )
import Control.Exception
  ( AsyncException (ThreadKilled), SomeException, bracket, bracketOnError, catch
  , displayException, fromException, throwIO
  )
import Control.Monad (forM, forever, unless, void, when)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Traversable (mapAccumL)
import GameIO.Audio qualified as Audio

data Listening = Listening
  { device :: !Audio.Audio
  , album :: !Album
  , ambienceClip :: !Audio.PCM
  , playback :: !(MVar Playback)
  , supplierFinished :: !(MVar (Either SomeException ()))
  }

data Album = Album
  { pieces :: !(NonEmpty Piece)
  , albumFrames :: !Int
  , sampleRate :: !Int
  , channels :: !Audio.Channels
  }

data Piece = Piece
  { number :: !Int
  , startFrame :: !Int
  , source :: !Audio.PCMSource
  }

data Playback = Playback
  { music :: !Music
  , ambience :: !Ambience
  , volume :: !Float
  , opening :: !Float
  }

data Music = Music
  { stream :: !Audio.AudioStream
  , origin :: !Int
  , supply :: !Supply
  }

data Supply = Supply !Piece !Audio.PCMReader

data Ambience = Unopened | Playing !Audio.Voice | Paused !Audio.Voice

-- | Start a looping album, initially muted. Album WAVs must use a common
-- sample rate and channel layout. Acquisition errors precede the action.
withListening :: [FilePath] -> FilePath -> (Listening -> IO a) -> IO a
withListening paths ambiencePath action = do
  recordings <- loadAlbum paths
  environment <- Audio.loadWav ambiencePath
  Audio.withAudio Audio.defaultAudioConfig $ \audio -> do
    first <- openMusic audio recordings 0 (firstPiece recordings)
    state <- newMVar (Playback first Unopened 0 0)
    finished <- newEmptyMVar
    let listening = Listening audio recordings environment state finished
    Audio.resumeVoice (musicVoice first)
    bracket
      (forkFinally (supplyAudio listening) (putMVar finished))
      (\worker -> killThread worker >> void (readMVar finished))
      (const (action listening))

loadAlbum :: [FilePath] -> IO Album
loadAlbum [] = ioError (userError "The album has no pieces.")
loadAlbum (firstPath : remainingPaths) = do
  first <- Audio.loadWavSource firstPath
  let rate = Audio.sourceSampleRate first
      layout = Audio.sourceChannels first
  remaining <- forM remainingPaths $ \path -> do
    recording <- Audio.loadWavSource path
    unless (Audio.sourceSampleRate recording == rate && Audio.sourceChannels recording == layout) $
      ioError (userError ("Album WAV has a different sample rate or channel layout: " ++ path))
    pure recording
  let addPiece (!index, !offset) recording =
        ((index + 1, offset + Audio.sourceFrames recording), Piece index offset recording)
      ((_, frames), entries) = mapAccumL addPiece (0, 0) (first :| remaining)
  pure (Album entries frames rate layout)

firstPiece :: Album -> Piece
firstPiece recordings = case pieces recordings of
  first :| _ -> first

pieceAt :: Album -> Int -> Piece
pieceAt recordings frame = case pieces recordings of
  first :| rest -> locate first rest
  where
    offset = frame `mod` albumFrames recordings
    locate _ (next : rest) | startFrame next <= offset = locate next rest
    locate current _ = current

following :: Album -> Piece -> Piece
following recordings piece = pieceAt recordings (startFrame piece + Audio.sourceFrames (source piece))

openMusic :: Audio.Audio -> Album -> Float -> Piece -> IO Music
openMusic audio recordings gain piece =
  bracketOnError
    (Audio.openStream audio (sampleRate recordings) (channels recordings) capacity)
    (Audio.stopVoice . Audio.streamVoice) $ \queue -> do
      Audio.setVoiceGain (Audio.streamVoice queue) gain
      initial <- openSupply piece
      buffered <- fillStream recordings queue initial
      pure (Music queue (startFrame piece) buffered)
  where
    capacity = max (3 * blockFrames) (sampleRate recordings * 3 `div` 4)

musicVoice :: Music -> Audio.Voice
musicVoice = Audio.streamVoice . stream

openSupply :: Piece -> IO Supply
openSupply piece = Supply piece <$> Audio.openPCMReader (source piece) 0

blockFrames :: Int
blockFrames = 4096

-- The queue spans piece boundaries, so the mixer can interpolate through each
-- boundary using the first frame of the next PCM block.
fillStream :: Album -> Audio.AudioStream -> Supply -> IO Supply
fillStream recordings queue initial = do
  available <- Audio.streamWritableFrames queue
  fill available initial
  where
    fill remaining current@(Supply piece reader)
      | remaining < blockFrames = pure current
      | otherwise = do
          block <- Audio.readPCMBlock reader blockFrames
          case block of
            Nothing -> openSupply (following recordings piece) >>= fill remaining
            Just pcm -> do
              written <- Audio.writeStream queue pcm
              unless (written == Audio.pcmFrames pcm) (ioError (userError "Album audio queue refused a block."))
              fill (remaining - written) current

supplyAudio :: Listening -> IO ()
supplyAudio listening = forever $ do
  threadDelay 100000
  modifyMVarMasked_ (playback listening) $ \state -> do
    let current = music state
    fed <- fillStream (album listening) (stream current) (supply current)
    pure state {music = current {supply = fed}}

-- | Master volume and window opening, in the range 0 to 1. A closed window
-- pauses the environment loop at its cursor. The album keeps its own clock.
setMix :: Listening -> Float -> Float -> IO ()
setMix listening requestedVolume requestedOpening = ignoreClosedEndpoint $
  modifyMVarMasked_ (playback listening) $ \state -> do
    if master == volume state && open == opening state
      then pure state
      else do
        when (master /= volume state) (Audio.setVoiceGain (musicVoice (music state)) master)
        environment <- mixAmbience listening master open (ambience state)
        pure state {ambience = environment, volume = master, opening = open}
  where
    master = unit requestedVolume
    open = unit requestedOpening
    unit value
      | isNaN value = 0
      | otherwise = max 0 (min 1 value)

mixAmbience :: Listening -> Float -> Float -> Ambience -> IO Ambience
mixAmbience listening master open environment = case environment of
  Unopened | open > 0 -> do
    options <- either throwIO pure (Audio.voiceOptions Audio.Loop gain 0)
    Playing <$> Audio.playSound (device listening) (ambienceClip listening) options
  Playing voice | open == 0 -> do
    Audio.pauseVoice voice
    Audio.setVoiceGain voice 0
    pure (Paused voice)
  Playing voice -> Audio.setVoiceGain voice gain >> pure environment
  Paused voice | open > 0 -> do
    Audio.setVoiceGain voice gain
    Audio.resumeVoice voice
    pure (Playing voice)
  _ -> pure environment
  where
    gain = master * open

-- | Start the piece after the one currently being mixed. Prepare the new
-- queue before retiring the old voice so a preparation failure preserves it.
nextPiece :: Listening -> IO ()
nextPiece listening = ignoreClosedEndpoint $
  modifyMVarMasked_ (playback listening) $ \state -> do
    let current = music state
        recordings = album listening
    heard <- Audio.readVoice (musicVoice current)
    let target = following recordings (currentPiece recordings current heard)
    bracketOnError
      (openMusic (device listening) recordings (volume state) target)
      (Audio.stopVoice . musicVoice) $ \replacement -> do
        Audio.stopVoice (musicVoice current)
        Audio.resumeVoice (musicVoice replacement)
        pure state {music = replacement}

ignoreClosedEndpoint :: IO () -> IO ()
ignoreClosedEndpoint action = action `catch` \issue -> case issue of
  Audio.AudioNotRunning -> pure ()
  Audio.VoiceInactive -> pure ()
  other -> throwIO other

currentPiece :: Album -> Music -> Audio.VoiceSnapshot -> Piece
currentPiece recordings current heard =
  pieceAt recordings (origin current + Audio.voiceSourceFrame heard)

pieceIndex :: Listening -> IO Int
pieceIndex listening = withMVar (playback listening) $ \state -> do
  let current = music state
  heard <- Audio.readVoice (musicVoice current)
  pure (number (currentPiece (album listening) current heard))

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
  let current = music state
      recordings = album listening
  stats <- Audio.readAudioStats (device listening)
  heard <- Audio.readVoice (musicVoice current)
  environment <- case ambience state of
    Unopened -> pure ["ambience=off"]
    Playing voice -> ambienceHealth "playing" voice
    Paused voice -> ambienceHealth "paused" voice
  supplier <- tryReadMVar (supplierFinished listening)
  let position = Audio.voiceSourceFrame heard
      piece = currentPiece recordings current heard
      elapsed = (origin current + position) `mod` albumFrames recordings - startFrame piece
  pure $ unwords $
    [ "status=" ++ show (Audio.audioStatus stats)
    , "packets=" ++ show (Audio.submittedPackets stats)
    , "starved=" ++ show (Audio.streamStarvedFrames stats)
    , "piece=" ++ show (number piece)
    , "musicFrame=" ++ show position
    , "pieceFrame=" ++ show elapsed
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
