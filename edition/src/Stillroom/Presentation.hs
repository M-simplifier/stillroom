-- | The image the listener can click is the one that made it to the
-- screen. A request to draw a new one does not replace it.
module Stillroom.Presentation
  ( Surface, initial, bounds, pending, visibleAt, afterFrame ) where

import GameIO.Graphics (FrameStatus(..))
import Stillroom.Desk (Point, View(..))

data Surface = Surface !Point !View !Bool

initial :: Point -> Surface
initial size = Surface size Clear True

bounds :: Surface -> Point
bounds (Surface size _ _) = size

pending :: Surface -> Bool
pending (Surface _ _ waiting) = waiting

visibleAt :: Surface -> Point -> View
visibleAt (Surface size visible _) current
  | current == size = visible
  | otherwise = Clear

afterFrame :: Surface -> Point -> View -> FrameStatus -> Surface
afterFrame previous size offered result = case result of
  FramePresented       -> Surface size offered False
  FrameDeferred        -> Surface size (visibleAt previous size) True
  FrameRecreatePending -> initial size
  FrameMinimized       -> Surface size Clear False
