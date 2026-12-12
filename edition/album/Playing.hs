module Playing
  ( Phrase, Bar, Part(..), Piece(..), Beat, Key, arpeggio, bars, echo, lean, line, perform ) where

import qualified Aya.Time as Time
import Control.Monad (unless)
import Data.List (sort)
import System.IO (IOMode(WriteMode), withFile, hSetEncoding, utf8, hPutStrLn)

data Written
data Sounding
type Beat = Rational
type Key = Int
-- Notes in a bar have an offset, duration and pitch. Only the onset belongs
-- to this bar. The finger is free to stay down over the next downbeat.
type Bar = [(Beat, Beat, Key)]
type Phrase = [(Beat, Beat, Key, Double)]
data Part = Keys | Felt | Tines | Palm | Bow | Air | Drop deriving Show
data Piece = Piece String Int Int Int [(Beat, Beat)] [(Part, Phrase)]

line :: Double -> Bar -> Phrase
line strength = zipWith play (cycle [1,0.87,0.95,0.81,0.85])
  where play k (at,d,p) = (at,d,p,k*strength)

echo :: Beat -> Int -> Double -> Phrase -> Phrase
echo delay interval factor notes =
  [(at+delay,d,p+interval,v*factor) | (at,d,p,v) <- notes]

lean :: [Double] -> [Phrase] -> [Phrase]
lean weights = zipWith (echo 0 0) (weights ++ repeat 1)

bars :: Beat -> [Phrase] -> Phrase
bars meter = concat . zipWith (\i -> echo (i*meter) 0 1) [0..]

arpeggio :: Double -> [(Beat, Beat, Double)] -> [Key] -> Phrase
arpeggio level = zipWith (\(t,d,v) p -> (t,d,p,v*level))

-- Each knot says how many hundredths of a beat a hand is late (+) or early (-).
-- Move releases along with attacks, retaining the crossing of voices.
perform :: Piece -> IO ()
perform (Piece ident bpm meter count breathing parts) = do
  let end = fromIntegral (meter*count)
  clock <- either (fail . show) pure $ Time.through
    [(Time.At t,Time.At (t+d/100)) | (t,d) <- breathing ++ [(end,0)]]
  let warp :: Beat -> Beat
      warp = Time.coordinate . Time.advance (clock :: Time.Clock Written Sounding) . Time.At
      strike (t,d,p,v) =
        let at = warp (t+0.08)
            off = warp (t+d+0.08)
        in [fromRational at, fromRational (off-at), fromIntegral p, v]
      safe (t,d,p,v) = t+0.08 >= 0 && d > 0 && t+d+0.08 <= end &&
                        p >= 0 && p <= 127 && v > 0 && v <= 1
      save h (part,phrase) = do
        unless (not (null phrase) && all safe phrase) $
          fail (ident ++ " / " ++ show part ++ " " ++ show (filter (not . safe) phrase))
        hPutStrLn h (show part ++ " " ++ show (sort (map strike phrase)))
  withFile (ident ++ ".take") WriteMode $ \h -> do
    hSetEncoding h utf8
    hPutStrLn h (show [bpm,meter,count])
    mapM_ (save h) parts
