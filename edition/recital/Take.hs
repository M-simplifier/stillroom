-- Offline views of the same score. No audio device or environment track.
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Array (listArray, (!))
import Data.Set qualified as Set
import GameIO.Animation (sample)
import GameIO.Audio.Score (StereoSample (..), writeWave)
import Stillroom.Route (line, mood)
import Stillroom.Score (Bank, loadBank, sampleRate, passage)
import Stillroom.Score.Writing (Note (..), Part (..), page)
import System.Directory (doesPathExist)
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["check"] -> loadBank "instrument" >>= check
    [mode, music, coast, seconds, out]
      | mode == "ride" || mode == "desk"
      , Just first <- readMaybe music, first >= 0
      , Just view <- readMaybe coast, view >= 0, view <= (10 ^ (12 :: Int) :: Integer)
      , Just lengthSec <- readMaybe seconds, lengthSec >= 1, lengthSec <= 1800 -> do
          exists <- doesPathExist out
          when exists (die "Please choose a new output file.")
          bank <- loadBank "instrument"
          let count = lengthSec * sampleRate
          writeWave out sampleRate count
            (performance bank (mode == "ride") first view count)
    _ -> die "From edition: Take check | Take ride|desk MUSIC_SECONDS COAST_SECONDS LENGTH_SECONDS OUT.wav"

performance :: Bank -> Bool -> Integer -> Integer -> Int -> (Int -> StereoSample)
performance bank ride first view count =
  let block = 2048
      chunks = div (count-1) block + 1
      weather i = mood (sample (fromInteger view + elapsed i) line)
      elapsed i | ride = fromIntegral i / fromIntegral sampleRate
                | otherwise = 0
      render b =
        let offset = b*block
            start = first * toInteger sampleRate + toInteger offset
            from = weather offset
            to = weather (offset + block)
            a = passage bank from start block
            z = passage bank to start block
        in if from == to then a else \i ->
             let t = fromIntegral i / fromIntegral (block-1)
                 x = t*t*(3-2*t)
                 blend l r = (1-x)*l + x*r
                 StereoSample al ar = a i
                 StereoSample zl zr = z i
             in StereoSample (blend al zl) (blend ar zr)
      score = listArray (0,chunks-1) (map render [0..chunks-1])
  in \i -> let (b,j) = divMod i block in (score ! b) j

-- Check exact, unquantized samples under irregular buffer boundaries and
-- at times too large to represent as a floating-point sample count.
check :: Bank -> IO ()
check bank = do
  let lengths = [1,3,1024,257,5,477,4096,11501,446,14888,183,17,13,14111,3791,4]
      positions = [0,1,1483000,1563800,48000*192-500,48000*6000,10^(34::Int)]
      voice = passage bank (0.3,0.8,0.1)
      safe (StereoSample l r) = abs l < 0.404 && abs r < 0.404
  forM_ positions $ \start -> do
    let whole = voice start (sum lengths)
    forM_ (zip (scanl (+) 0 lengths) lengths) $ \(offset,n) -> do
      let piece = voice (start + toInteger offset) n
          same i = safe (piece i) && piece i == whole (offset+i)
      unless (all same [0..n-1]) $
        die ("Unexpected sample at block " ++ show (start,offset,n))
  putStrLn (show (sum lengths * length positions) ++ " frames match.")
  let chordLine i = [(p == Bass,k) | Note _ p k _ _ <- page i, p == Bass || p == Song || p == Whisper]
      routes = Set.fromList [chordLine i | i <- [0 .. 2699]]
  putStrLn (show (Set.size routes) ++ " distinct bass and melody lines in the first 2700 pages.")
  unless (Set.size routes > 2600) (die "Too many repeated phrases.")
  let start = 6 * toInteger sampleRate
      excerpt sky = passage bank sky start 4096
      day = excerpt (0,0,0)
  unless (any (\i -> day i /= StereoSample 0 0) [0..4095]) $
    die "Unexpected silence in the opening."
  forM_ [(1,0,0),(0,1,0),(0,0,1)] $ \sky -> do
    let other = excerpt sky
    unless (any (\i -> day i /= other i) [0..4095]) $
      die ("Missing weather response " ++ show sky)
  putStrLn "Night, rain and green each affect the opening."
