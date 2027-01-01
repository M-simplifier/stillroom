-- | A score in geographical time. The same coordinate determines both
-- the arrangement in the headphones and the light on the coast.
module Stillroom.Route
  ( Route(..), Island(..), Weather(..), line, mood, placeName, keyAt ) where

import Data.Bits (shiftR, xor)
import Data.Fixed (mod')
import Data.Word (Word64)
import GameIO.Animation (Anim, fromFunction, applyEasing, smoothstep)
import Itonami.Relay qualified as Ferry
import Utsuroi.Sheet qualified as Sea

data Weather = Weather
  { night :: !Double, shower :: !Double, grove :: !Double
  , elevation :: !Double, azimuth :: !Double
  } deriving (Eq, Show)

data Island = Island
  { key :: !Int, centre :: !Double, waterline :: !Double, spanPx :: !Double
  } deriving (Eq, Show)

data Route = Route
  { west :: !Island, east :: !Island, following :: !Int
  , light :: !Weather, breeze :: !Double, seaAngle :: !Double, rainTime :: !Double
  , ferryX :: !Double, ferryY :: !Double
  , hamletX :: !Double, postX :: !Double, grassX :: !Double
  } deriving (Eq, Show)

mood :: Route -> (Float, Float, Float)
mood r = (realToFrac (night w),realToFrac (shower w),realToFrac (grove w))
  where w = light r

placeName :: Route -> String
placeName r
  | shower w > 0.45 = "雨の入江"
  | night w > 0.6 = "月の渡し"
  | elevation w > 0.5 = "青の群島"
  | azimuth w < 0 = "朝の水路"
  | otherwise = "潮待ち線"
  where w = light r

-- Random access, including across a checkpoint. No history of the islands
-- already seen is needed. Every stretch of twelve contains twelve motifs.
pick :: Int -> Int -> Double
pick n salt = fromIntegral (z `shiftR` 11) * (1 / 9007199254740992)
  where
    x = fromIntegral n * 0x9e3779b97f4a7c15 + fromIntegral salt :: Word64
    y = (x `xor` shiftR x 30) * 0xbf58476d1ce4e5b9
    z = (y `xor` shiftR y 27) * 0x94d049bb133111eb

keyAt :: Int -> Int
keyAt 0 = 0
keyAt 1 = 1
keyAt n = n*12 + (step*index+offset) `mod` 12
  where
    (group,index) = n `divMod` 12
    step = if group == 0 then 1 else if pick group 9 > 0.5 then 5 else 7
    offset = if group == 0 then 0 else floor (12 * pick group 17)

ease :: Double -> Double -> Double -> Double
ease a b x = applyEasing smoothstep (max 0 (min 1 ((x-a)/(b-a))))

islandAt :: Int -> Double -> Island
islandAt n x = Island (keyAt n) (x + drift) (562 + 64 * nearness) (805 + 440*nearness)
  where
    nearness = if n == 0 then 0.87 else pick n 633
    drift = if n == 0 then 0 else 108 * (pick n 311 - 0.5)

-- The tide is independent of the railway and the time of day. A new
-- service replaces the previous one only after the wake leaves the frame.
crossing :: Double -> (Double,Double)
crossing t =
  let age = case Ferry.relay (-73000) 173000 0 167000 of
        Right line' -> fromInteger (Ferry.age (Ferry.latest (floor (1000*t)) line')) / 1000
        Left _ -> 0
      x = 1860 - 12.4*age
      waves a u v = 1.15 * sin (1.7*a+u*0.024) + 0.56 * cos (2.4*a+v*0.08)
      bob = maybe 0 Sea.height (Sea.heightAt waves t x 640)
  in (x,646 + bob)

line :: Anim Route
line = fromFunction $ \t ->
  let u = t / 71 + 0.30
      (n,f) = properFraction u
      x = 800 - 1560*f
      solar = 2*pi*(t / 473 - 0.041)
      altitude = -sin solar
      dark = ease 0.08 (-0.50) altitude
      (s,d) = properFraction (t / 171 + 0.041)
      cloud = ease 0.11 0.41 d * ease 0.92 0.57 d * (0.16 + 0.84 * pick s 914)
      green = pick n 978 + (pick (n+1) 978 - pick n 978)*ease 0 1 f
      sky = Weather dark cloud green altitude (cos solar)
      (boat,bob) = crossing t
      wind = 0.46 + 0.17*sin(t*0.41) + 0.15*sin(t*0.73) + 0.2*cloud
      pass width initial velocity = mod' (initial + t * velocity) width
  in Route (islandAt n x) (islandAt (n+1) (x+1560)) (keyAt (n+2)) sky wind
       (mod' t (2000*pi)) (mod' t 171) boat bob (pass 2830 2130 (-6.9)-880)
       (pass 1500 691 (-176)) (pass 1660 0 (-213))
