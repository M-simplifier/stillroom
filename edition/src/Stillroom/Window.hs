-- | A journey is measured in time spent looking. Wall time may pass freely
-- between two rides. The shutter has its own short life on the wall clock.
module Stillroom.Window
  ( Window, Aspect(..), Action(..), begin, advance, act
  , aspect, watched, openness, settled, seconds, tide
  ) where

import Data.Word (Word64)
import GameIO.Animation qualified as A

data Aspect = Desk | Riding deriving (Eq, Show)
data Action = Click | Leave deriving (Eq, Show)

-- Durations are integral nanoseconds. No clock drift from frame subdivision.
-- The last field is exposure on a common grid for the two fade durations.
data Window = Window !Aspect !Integer !Integer deriving (Eq, Show)

begin :: Integer -> Window
begin t = Window Desk (max 0 t) 0

aspect :: Window -> Aspect
aspect (Window a _ _) = a

watched :: Window -> Integer
watched (Window _ t _) = t

travel, openingTime, closingTime :: Integer
openingTime = 840000000
closingTime = 420000000
travel = lcm openingTime closingTime

settled :: Window -> Bool
settled (Window a _ f) = f == if a == Desk then 0 else travel

openness :: Window -> Double
openness (Window _ _ f) =
  A.applyEasing A.smoothstep (fromInteger f / fromInteger travel)

advance :: Word64 -> Window -> Window
advance ns (Window a t f) = case a of
  Desk   -> Window Desk t (max 0 (f - dt * (travel `div` closingTime)))
  Riding -> Window Riding (t + dt) (min travel (f + dt * (travel `div` openingTime)))
  where dt = toInteger ns

act :: Action -> Window -> Window
act action (Window a t f) = Window next t f
  where next = case (action, a) of
          (Click, Desk) -> Riding
          _ -> Desk

seconds :: Window -> Double
seconds w = fromInteger (watched w) * 1e-9

-- | Compose a scene on the travel clock. A stop can have any duration.
tide :: Window -> A.Anim a -> a
tide w = A.sample (seconds w)
