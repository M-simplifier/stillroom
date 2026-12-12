-- | The scenery is a score. Each part is free to have its own period.
-- The interpreter, and only the interpreter, decides when to sample it.
module Stillroom.Route
  ( Route(..), Crossing(..), Lighting(..), Chapter(..), chapterName
  , line, nextChapter, chapterAt, lengthOfDay
  ) where

import GameIO.Animation (Anim, fromFunction, applyEasing, smoothstep, lerp)
import Data.Fixed (mod')

data Crossing = Crossing
  { capeLeft :: !Double, hamletLeft :: !Double
  , ferryLeft :: !Double, swallowsLeft :: !Double
  , poleLeft :: !Double, grassLeft :: !Double
  } deriving (Show, Eq)

-- Coefficients of the same print under different light.
data Lighting = Lighting { night :: !Double, shower :: !Double } deriving (Show, Eq)
data Route = Route
  { crossing :: !Crossing
  , light :: !Lighting
  , breeze :: !Double
  , seaAngle :: !Double
  } deriving (Show, Eq)

data Chapter = Sun | Rain | Moon deriving (Eq,Show,Enum,Bounded)

chapterName :: Chapter -> String
chapterName Sun = "潮待ち線"
chapterName Rain = "雨の入江"
chapterName Moon = "月の渡し"

lengthOfDay :: Double
lengthOfDay = 540

chapterAt :: Double -> Chapter
chapterAt t
  | d < 144 = Sun
  | d < 285 = Rain
  | d < 477 = Moon
  | otherwise = Sun
  where d = mod' t lengthOfDay

-- A chapter jump is an explicit choice on the desk. Ordinary travel
-- always continues into the next light without a menu or a cut.
nextChapter :: Double -> Integer
nextChapter t = round ((base + start) * 1e9)
  where
    d = mod' t lengthOfDay
    base = t - d
    start | d < 144 = 193
          | d < 285 = 365
          | d < 477 = lengthOfDay
          | otherwise = lengthOfDay + 193

-- Keep the wrap off stage, with a full image on each side of the join.
passing :: Double -> Double -> Double -> Double -> Anim Double
passing width period initial velocity = fromFunction $ \t ->
  mod' (width + initial + t * velocity) period - width

crossings :: Anim Crossing
crossings = Crossing
  <$> passing 1300 3060 (-490) (-7.3)
  <*> passing 732 2470 1440 (-4.4)
  <*> passing 180 2050 827 2.48
  <*> passing 65 1930 797 4.58
  <*> passing 120 1500 682 (-176)
  <*> passing 1660 1660 0 (-213)

-- One curve conducts both the tremor of highlights and the coastal wind.
gust :: Anim Double
gust = fromFunction $ \t -> curve (mod' t 24) (0,0.22)
  [(3.7,0.39),(6,0.28),(10.9,0.92),(15.4,0.20),(19,0.55),(22,0.27),(24,0.22)]
  where
    curve _ (_,a) [] = a
    curve t (s,a) ((end,b):xs)
      | t <= end = lerp (applyEasing smoothstep ((t-s)/(end-s))) a b
      | otherwise = curve t (end,b) xs

daylight :: Anim Lighting
daylight = fromFunction $ \t ->
  let d = mod' t lengthOfDay
      ease a b = applyEasing smoothstep (max 0 (min 1 ((d-a)/(b-a))))
  in Lighting (ease 236 330 - ease 428 526) (ease 98 184 - ease 243 315)

line :: Anim Route
line = Route <$> crossings <*> daylight <*> gust <*> fromFunction (\t -> mod' t (2*pi*100))
