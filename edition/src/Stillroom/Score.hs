{-# LANGUAGE OverloadedStrings #-}

-- | Stillroom's frame-addressable keyboard. One strike, including its
-- room, is taken from an Aya recording. No part of the tune is a loop.
module Stillroom.Score (Bank, loadBank, sampleRate, passage) where

import Control.Monad (unless)
import Data.Array.ST (newArray_, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, (!))
import Data.ByteString qualified as BS
import Data.ByteString.Builder (toLazyByteString, word16LE, word32LE)
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int16)
import GameIO.Audio.Score (StereoSample (..))
import Stillroom.Score.Writing (Note (..), Part (..), notes, sampleRate)
import System.FilePath ((</>))

type Samples = UArray Int Int16
data Keyboard = Keyboard !Int !Int !Int !Samples
data Bank = Bank !Keyboard !Keyboard !Keyboard !Keyboard

-- The four waves have a deliberately narrow format, written by Keys.py.
-- Verify their entire header and size before any key can be played.
keyFrames :: Int
keyFrames = 6 * 24000

loadBank :: FilePath -> IO Bank
loadBank folder = Bank <$> readKeys "linen.wav" 34 3 17
                       <*> readKeys "sun.wav"   34 3 17
                       <*> readKeys "sail.wav"  43 4 8
                       <*> readKeys "bead.wav"  62 3 9
  where
    readKeys name low step count = do
      let path = folder </> name
          bytes = 4 * keyFrames * count
          header = BL.toStrict . toLazyByteString $
            "RIFF" <> word32LE (fromIntegral bytes + 36) <> "WAVEfmt " <>
            word32LE 16 <> word16LE 1 <> word16LE 2 <> word32LE 24000 <>
            word32LE 96000 <> word16LE 4 <> word16LE 16 <>
            "data" <> word32LE (fromIntegral bytes)
      wave <- BS.readFile path
      unless (BS.length wave == 44 + bytes && header == BS.take 44 wave) $
        ioError (userError ("Invalid Stillroom instrument: " ++ path))
      let !keys = Keyboard low step count (unpack (BS.drop 44 wave))
      pure keys

unpack :: BS.ByteString -> Samples
unpack pcm = runSTUArray $ do
  let count = div (BS.length pcm) 2
  result <- newArray_ (0, count - 1)
  let copy !i
        | i >= count = pure ()
        | otherwise = do
            let byte j = fromIntegral (BS.index pcm j) :: Int16
                x = byte (2*i) + byte (2*i+1) * 256
            writeArray result i x
            copy (i+1)
  copy 0
  pure result

-- The scene moves the parts nearer or further away. It cannot change
-- their phase, switch keys mid-strike or interrupt a decaying sound.
type Weather = (Float, Float, Float)

seat :: Bank -> Weather -> Part -> (Keyboard, Float, Float)
seat (Bank linen sun sail bead) (night, rain, green) part = case part of
  Song    -> (sun,   0.346 - 0.076*night - 0.036*rain,   0.046)
  Whisper -> (linen, 0.347 - 0.034*night,                 0.042)
  Bass    -> (linen, 0.260 - 0.034*rain,                 -0.075)
  Inside  -> (linen, 0.218 + 0.024*green,                -0.038)
  Answer  -> (linen, 0.172 + 0.080*night,                -0.010)
  Strings -> (sail,  0.012 + 0.039*night + 0.060*green, -0.053)
  Drops   -> (bead,  0.014 + 0.028*night + 0.097*rain,   0.150)

-- Origin and end are local to the output block. Damping is relative to
-- the attack. The source is interleaved and the stride is in frames.
data Voice = Voice !Int !Int !Int !Float !Samples !Int !Double !Float !Float

strike :: Bank -> Weather -> Integer -> Note -> Voice
strike bank weather start (Note at part midi hold touch) =
  Voice origin (origin + duration) hold fade pcm offset stride
    (gain * (1-pan)) (gain * (1+pan))
  where
    (Keyboard low step count pcm, level, pan) = seat bank weather part
    index = min (count-1) (max 0 (div (midi-low + div step 2) step))
    offset = index * 2 * keyFrames
    stride = 0.5 * 2 ** (fromIntegral (midi - low - index*step) / 12)
    origin = fromInteger (at - start)
    gain = touch * level * (1.34 / 32768)
    release = case part of
      Strings -> 2.30
      Drops -> 2.40
      Bass -> 1.36
      _ -> 0.84 + 0.31 * fromIntegral hold / fromIntegral sampleRate :: Double
    tailFrames = round (release * fromIntegral sampleRate)
    duration = min (floor (fromIntegral (keyFrames - 1) / stride)) (hold + tailFrames)
    fade = 1 / fromIntegral tailFrames

mix :: [Voice] -> Int -> StereoSample
mix voices i = go voices 0 0
  where
    go [] !l !r = StereoSample (guardPeak l) (guardPeak r)
    go (Voice start end hold fade pcm offset stride gl gr : rest) !l !r
      | i < start || i >= end = go rest l r
      | otherwise =
          let age = i - start
              x = fromIntegral age * stride
              j = truncate x
              ratio = realToFrac (x - fromIntegral j)
              k = offset + 2 * j
              sample n = fromIntegral (pcm ! n)
              {-# INLINE sample #-}
              interpolate n = let a = sample n in a + ratio * (sample (n+2) - a)
              {-# INLINE interpolate #-}
              q = fromIntegral (age - hold) * fade
              env = if age <= hold then 1 else 1 - q*q*(3-2*q)
          in go rest (l + gl * env * interpolate k) (r + gr * env * interpolate (k+1))

-- Leave normal dynamics untouched. Even a pathological pile-up leaves
-- the rest of the mix more than half the available headroom.
guardPeak :: Float -> Float
guardPeak x
  | x > 0.32 = 0.32 + knee (x - 0.32)
  | x < -0.32 = -0.32 - knee (-x - 0.32)
  | otherwise = x
  where knee d = d / (1 + 12*d)

-- | Night, rain, green (each 0..1), absolute first frame, length, then
-- a zero-based index. Share the resulting function for the whole block.
-- Long offline renders split lazily to keep the active voice set small.
passage :: Bank -> Weather -> Integer -> Int -> (Int -> StereoSample)
passage bank (n,r,g) first count = block first count
  where
    unit x | isNaN x = 0
           | otherwise = max 0 (min 1 x)
    weather = (unit n, unit r, unit g)
    block start size
      | size > 16384 =
          let half = div size 2
              before = block start half
              after = block (start + toInteger half) (size-half)
          in \i -> if i < half then before i else after (i-half)
      | otherwise =
          let active = [v | note <- notes start size
                         , let v@(Voice _ end _ _ _ _ _ _ _) = strike bank weather start note
                         , end > 0]
          in \i -> if i < 0 || i >= size then StereoSample 0 0 else mix active i
