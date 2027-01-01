-- | Ordered events, including focus changes, reach one reducer.
-- Its only output is a new room and the effects requested by that input.
module Stillroom.Room
  ( Room, Effect(..), start, window, reduce, elapse, awake, desk
  , remember, recall, cursor, checkpoint, volume, quiet, changed, gainOf, showTools, sleepMillis
  , showLevel, awaitFocus, targets, reduceOn
  ) where

import Data.Word (Word64)
import GameIO.Animation qualified as A
import GameIO.Platform qualified as P
import Stillroom.Window qualified as W
import Stillroom.Desk qualified as D
import Text.Read (readMaybe)

-- Only a held slider survives the timeout. Neither a pointer nor a hint
-- belongs in a bookmark.
data Ink = Gone | Glimpse !D.View !Word64 | Adjusting deriving (Eq,Show)

data Room = Room
  { window :: !W.Window
  , cursor :: !Integer
  , volume :: !Int
  , quiet :: !Bool
  , ink :: !Ink
  , hot :: !(Maybe D.Target)
  , fullscreen :: !Bool
  , focused :: !Bool
  } deriving (Eq,Show)

data Effect = Quit | Fullscreen | Grab Bool | Save deriving (Eq,Show)

start :: Room
start = Room (W.begin 0) 0 60 False (Glimpse D.Controls 3600000000) Nothing False True

-- A real window may first appear behind another application. Win32 still
-- sends pointer moves, even when this window has never received focus.
awaitFocus :: Room -> Room
awaitFocus r = r {focused=False}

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
      if n > 100 || t > 10^(19::Int) then Nothing else do
        -- Having travelled is enough to know the gesture. On later visits
        -- let the bookmark fill the window, except for a hint about silence.
        let restored = start {window=W.begin t, cursor=f, volume=fromInteger n, quiet=muted}
        Just $ if t == 0 then restored
               else if gainOf restored == 0 then showLevel restored
               else hide restored

showLevel :: Room -> Room
showLevel r = r {ink=Glimpse D.LevelOnly 1350000000,hot=Nothing}

gainOf :: Room -> Float
gainOf r | quiet r = 0
         | otherwise = fromIntegral (volume r) * 0.01

fade :: Word64
fade = 360000000

awake :: Room -> Bool
awake r = W.aspect (window r)==W.Riding || not (W.settled (window r)) ||
  case ink r of
    Glimpse _ t -> t < fade
    _ -> False

sleepMillis :: Room -> Word64
sleepMillis r = case ink r of
  Glimpse _ t | t >= fade -> 1 + (t - fade) `div` 1000000
  _ -> 60000

shown :: Room -> D.View
shown r = case ink r of
  Gone -> D.Clear
  Adjusting -> D.Controls
  Glimpse v _ -> v

showTools :: Room -> Bool
showTools r = shown r /= D.Clear

desk :: Room -> D.Desk
desk r = D.Desk (shown r) (hot r) (volume r) (quiet r) (fullscreen r) opacity
  where
    opacity = case ink r of
      Gone -> 0
      Glimpse _ t | t < fade ->
        realToFrac (A.applyEasing A.smoothstep (fromIntegral t / fromIntegral fade))
      _ -> 1

-- Moving across the sky costs no frames. Only changes to visible ink matter.
changed :: Room -> Room -> Bool
changed old new = window old /= window new || desk old /= desk new

elapse :: Word64 -> Room -> Room
elapse dt r =
  let advanced = r {window=W.advance dt (window r)}
  in case ink r of
    Glimpse v t | dt < t -> advanced {ink=Glimpse v (t-dt)}
                | otherwise -> hide advanced
    _ -> advanced

hide :: Room -> Room
hide r = r {ink=Gone,hot=Nothing}

targets :: Room -> D.View
targets r | D.strength (desk r) < 0.25 = D.Clear
          | otherwise = shown r

-- For an event following a successful presentation of this exact room.
reduce :: D.Point -> Room -> P.WindowEvent -> (Room,[Effect])
reduce size r = reduceOn (targets r) size r

-- A batch of input can reveal controls and click in the same spot before
-- the renderer has had a chance to show them. Keep the last frame fixed
-- throughout the batch. A captured slider still accepts the final release.
reduceOn :: D.View -> D.Point -> Room -> P.WindowEvent -> (Room,[Effect])
reduceOn presented size r event = case event of
  P.CloseRequested -> (r, [Quit])
  P.WindowFocusChanged False -> leave r {focused=False}
  P.WindowFocusChanged True -> (r {focused=True},[])
  P.WindowResized w h | w<=0 || h<=0 -> leave r
  P.WindowResized{} | dragging -> (hide r,release ++ [Save])
                    | otherwise -> (r {hot=Nothing},[])
  P.WindowPointerCaptureLost | dragging -> (hide r,[Save])
  _ | not (focused r) -> same
  P.WindowPointerButton P.PointerLeft True x y
    | riding -> travel
    | otherwise -> case D.select layout (D.shared presented (targets r)) (x,y) of
        D.Volume n -> ((set n r) {ink=Adjusting,hot=Just D.Slider}, [Grab True])
        D.Full -> full
        D.Sound -> mute
        D.Travel -> travel
  P.WindowPointerButton P.PointerLeft False x y | dragging ->
    (reveal (x,y) (set (D.levelAt layout x) r),[Grab False,Save])
  P.WindowKeyChanged key | P.keyDown key && not (P.keyRepeated key) ->
    case P.keyVirtual key of
      0x1b | riding -> travel
           | fullscreen r -> full
           | otherwise -> (hide r,release)
      0x20 -> travel
      0x52 -> travel
      _ | riding -> same
      0x7a -> full
      0x4d -> mute
      0x26 -> adjust 5
      0x28 -> adjust (-5)
      _ -> same
  _ | riding -> same
  P.WindowPointerMoved x y
    | dragging -> (set (D.levelAt layout x) r,[])
    | W.settled pane && D.nearEdge layout (x,y) -> (reveal (x,y) r,[])
    | otherwise -> (r {hot=Nothing},[])
  P.WindowPointerWheel _ dy _ _ | dy /= 0 -> adjust (5 * signum dy)
  _ -> same
  where
    layout = D.layout size
    pane = window r
    riding = W.aspect pane==W.Riding
    dragging = ink r==Adjusting
    same = (r,[])
    release = [Grab False | dragging]
    leave s = (hide s {window=W.act W.Leave pane},release ++ [Save])
    travel = (hide r {window=W.act W.Click pane},release ++ [Save | riding])
    full = (r {fullscreen=not (fullscreen r),hot=Nothing},[Fullscreen])
    reveal p s = s {ink=Glimpse D.Controls 2100000000,hot=D.targetAt layout D.Controls p}
    feedback s
      | dragging = s
      | hot r /= Nothing = s {ink=Glimpse D.Controls 2100000000}
      | otherwise = showLevel s
    set n s = s {volume=max 0 (min 100 n), quiet=False}
    adjust n = (feedback (set (volume r+n) r),[Save])
    mute | volume r==0 = (feedback (set 45 r),[Save])
         | otherwise = (feedback r {quiet=not (quiet r)},[Save])
