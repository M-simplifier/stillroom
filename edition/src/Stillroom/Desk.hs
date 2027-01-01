-- | The empty part of the window has one action. Only the controls
-- actually on the glass can intercept it. Coordinates are client pixels.
module Stillroom.Desk
  ( Point, Layout, layout, scale, baseline, seal, speaker, track, corners
  , View(..), Target(..), Command(..), Desk(..)
  , nearEdge, targetAt, select, levelAt, shared
  ) where

type Point = (Int, Int)
data View = Clear | LevelOnly | Controls deriving (Eq, Show)
data Target = Loudspeaker | Slider | Screen deriving (Eq, Show)
data Command = Travel | Sound | Full | Volume Int deriving (Eq, Show)

-- Only controls present in both views can intercept a click.
shared :: View -> View -> View
shared Clear _ = Clear
shared _ Clear = Clear
shared Controls v = v
shared LevelOnly _ = LevelOnly

data Desk = Desk
  { view :: !View
  , hover :: !(Maybe Target)
  , gain :: !Int
  , silent :: !Bool
  , expanded :: !Bool
  , strength :: !Float
  } deriving (Eq, Show)

-- The stamp in the left corner is a hint. It has no hit box of its own.
-- The four measurements on the right place both the ink and the hot areas.
data Layout = Layout
  { scale :: !Float
  , baseline :: !Float
  , seal :: !Float
  , speaker :: !Float
  , track :: !(Float,Float)
  , corners :: !Float
  }

layout :: Point -> Layout
layout (width,height) = Layout s y (pad+22*s) (end-174*s) (end-145*s,end-57*s) end
  where
    w = fromIntegral width
    h = fromIntegral height
    s = max 0.92 (min 2.5 (min (w / 1160) (h / 652)))
    pad = 28*s
    y = h - 43*s
    end = w - pad - 22*s

nearEdge :: Layout -> Point -> Bool
nearEdge l (_,py) = fromIntegral py >= baseline l - 37*scale l

targetAt :: Layout -> View -> Point -> Maybe Target
targetAt l shown (px,py)
  | shown == Clear || abs (fromIntegral py - baseline l) > 22*s = Nothing
  | abs (x - speaker l) <= 22*s = Just Loudspeaker
  | x >= a - 6*s && x <= b + 6*s = Just Slider
  | shown == Controls && abs (x - corners l) <= 22*s = Just Screen
  | otherwise = Nothing
  where
    s = scale l
    x = fromIntegral px
    (a,b) = track l

select :: Layout -> View -> Point -> Command
select l shown p = case targetAt l shown p of
  Nothing -> Travel
  Just Loudspeaker -> Sound
  Just Slider -> Volume (levelAt l (fst p))
  Just Screen -> Full

levelAt :: Layout -> Int -> Int
levelAt l px = max 0 (min 100 (round ((fromIntegral px - a) * 100 / (b-a))))
  where (a,b) = track l
