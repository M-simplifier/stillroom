-- | Ordered events, including focus changes, reach one reducer.
-- Its only output is a new room and the effects requested by that input.
module Stillroom.Room
  ( Room, Effect(..), start, window, reduce, elapse, awake, desk, alpha
  , remember, recall, cursor, checkpoint, volume, quiet, changed, gainOf, showTools, sleepMillis
  ) where

import Data.Word (Word64)
import GameIO.Animation qualified as A
import GameIO.Platform qualified as P
import Stillroom.Window qualified as W
import Stillroom.Desk qualified as D
import Stillroom.Route (line, placeName)
import Text.Read (readMaybe)

data Room = Room
  { window :: !W.Window
  , cursor :: !Integer
  , volume :: !Int
  , quiet :: !Bool
  , pointer :: !(Maybe D.Point)
  , timeout :: !Word64
  , fullscreen :: !Bool
  , dragging :: !Bool
  } deriving (Eq,Show)

data Effect = Quit | Fullscreen | Grab Bool | Save deriving (Eq,Show)

start :: Room
start = Room (W.begin 0) 0 60 False Nothing 6400000000 False False

-- Save only durable choices. Transient interactions and focus cannot replay.
checkpoint :: Integer -> Room -> Room
checkpoint frame r = r {cursor = max 0 frame}

remember :: Room -> String
remember r = unwords ["SR3",show (W.watched (window r)),show (cursor r),show (volume r),show (quiet r)] ++ "\n"

-- Edition two knew nothing of these islands or this score. Inherit the
-- listener's level and mute preference without moving its own bookmark.
recall :: String -> Maybe Room
recall raw = case words raw of
  ["SR2",position,v,q] -> do
    _ <- number position
    readPlace "0" "0" v q
  ["SR3",position,frame,v,q] -> readPlace position frame v q
  _ -> Nothing
  where
    number s | null s || length s > 22 || any (\c -> c<'0' || c>'9') s = Nothing
             | otherwise = readMaybe s :: Maybe Integer
    readPlace position frame v q = do
      t <- number position
      f <- number frame
      n <- number v
      muted <- readMaybe q
      if n > 100 || t > 10^(19::Int) then Nothing else
        Just start { window=W.begin t, cursor=f, volume=fromInteger n, quiet=muted }

gainOf :: Room -> Float
gainOf r | quiet r = 0
         | otherwise = fromIntegral (volume r) * 0.01

awake :: Room -> Bool
awake r = W.aspect (window r) == W.Riding || not (W.settled (window r)) ||
          (timeout r > 0 && timeout r < fade)

-- Wait for input while still. The only deadline on the desk is disappearing ink.
sleepMillis :: Room -> Word64
sleepMillis r | awake r = 0
              | timeout r >= fade = 1 + (timeout r - fade) `div` 1000000
              | otherwise = 60000

fade :: Word64
fade = 440000000

showTools :: Room -> Bool
showTools r = timeout r > 0 && W.aspect (window r)==W.Desk

alpha :: Room -> Float
alpha r
  | not (showTools r) = 0
  | otherwise = realToFrac (A.applyEasing A.smoothstep (fromIntegral (timeout r) / fromIntegral fade))

desk :: Room -> Bool -> D.Desk
desk r ok = D.Desk (pointer r) (volume r) (quiet r) ok
                   (placeName (W.tide (window r) line)) (alpha r)

changed :: Room -> Room -> Bool
changed old new = window old /= window new || alpha old /= alpha new ||
  (showTools new && (pointer old /= pointer new || volume old /= volume new || quiet old /= quiet new))

elapse :: Word64 -> Room -> Room
elapse dt r = r {window = W.advance dt (window r),
                 timeout = if dragging r then timeout r else timeout r - min (timeout r) dt}

reduce :: D.Point -> Room -> P.WindowEvent -> (Room,[Effect])
reduce size r event = case event of
  P.CloseRequested -> (r, [Quit])
  P.WindowFocusChanged False -> (hide r {window=W.act W.Leave pane}, release ++ [Save])
  P.WindowResized w h | w<=0 || h<=0 -> (hide r {window=W.act W.Leave pane}, release ++ [Save])
  P.WindowPointerCaptureLost -> (r {dragging=False},[Save | dragging r])
  P.WindowPointerButton P.PointerLeft True x y
    | riding -> command D.Travel
    | alpha r < 0.3 -> command D.Travel
    | otherwise -> case D.select size (x,y) of
        D.Volume n -> (set n (reveal r) {dragging=True,pointer=Just (x,y)},[Grab True])
        other -> command other
  P.WindowPointerButton P.PointerLeft False _ _ | dragging r ->
    (r {dragging=False},[Grab False,Save])
  P.WindowKeyChanged key | P.keyDown key && not (P.keyRepeated key) ->
    case P.keyVirtual key of
      0x1b | riding -> command D.Travel
           | fullscreen r -> command D.Full
           | otherwise -> (hide r,release)
      0x20 -> command D.Travel
      0x52 -> command D.Travel
      _ | riding -> same
      0x7a -> command D.Full
      0x4d -> command D.Sound
      0x26 -> command (D.Volume (volume r+5))
      0x28 -> command (D.Volume (volume r-5))
      _ -> same
  _ | riding -> same
  P.WindowPointerMoved x y
    | dragging r -> (set (D.levelAt size x) (reveal r) {pointer=Just (x,y)},[])
    | otherwise -> ((reveal r){pointer=Just (x,y)},[])
  P.WindowPointerWheel _ dy _ _ | dy /= 0 -> command (D.Volume (volume r + 5 * signum dy))
  _ -> same
  where
    pane = window r
    riding = W.aspect pane==W.Riding
    same = (r,[])
    release = [Grab False | dragging r]
    hide s = s {timeout=0,pointer=Nothing,dragging=False}
    reveal s = s {timeout=3400000000}
    set n s = s {volume=max 0 (min 100 n), quiet=False}
    command D.Travel = (hide r {window=W.act W.Click pane},release ++ [Save | riding])
    command D.Sound
      | volume r==0 = (set 45 (reveal r),[Save])
      | otherwise = ((reveal r){quiet=not (quiet r)},[Save])
    command D.Full = ((reveal r){fullscreen=not (fullscreen r)},[Fullscreen])
    command (D.Volume n) = (set n (reveal r),[Save])
