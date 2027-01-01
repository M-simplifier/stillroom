module Main where
import GameIO.Graphics qualified as G
import GameIO.Platform qualified as P
import Stillroom.Room qualified as R
import Stillroom.Desk qualified as D
import Stillroom.Presentation qualified as Screen
import Stillroom.Window
import Stillroom.Route
import Data.List (sort)
import Control.Monad (forM_, unless)

check :: String -> Bool -> IO ()
check name p = unless p (fail name)

main :: IO ()
main = do
  let size = (640,360)
      hit x y = P.WindowPointerButton P.PointerLeft True x y
      apply r e = fst (R.reduce size r e)
      desk = R.start
      moving = R.elapse 2000000000 (apply desk (hit 14 14))
      leave = apply moving (P.WindowFocusChanged False)
      close = apply moving (hit 501 320)
      desktop = R.elapse 10000000000 desk
      display = D.view . R.desk
      move = P.WindowPointerMoved
      press vk = P.WindowKeyChanged (P.KeyMessage vk 0 False True False)
      wheel = P.WindowPointerWheel 0 120 144 20
      edge = apply desktop (move 434 320)
      level = apply desktop wheel
      click = D.select (D.layout size) D.Controls
  check "small window" (click (501,320) == D.Volume 50 && click (434,320) == D.Sound && click (594,320) == D.Full)
  check "horizon is part of the picture" (click (46,320) == D.Travel)
  check "the first visit gives a hint" (display desk == D.Controls && display desktop == D.Clear)
  check "crossing the window leaves it asleep" (not (R.changed desktop (apply desktop (move 412 211))))
  check "seek the lower edge" (display edge == D.Controls && D.hover (R.desk edge) == Just D.Loudspeaker)
  let batch base = R.reduceOn (R.targets base) size
      quick base x0 = batch base (fst (batch base base (move x0 320))) (hit x0 320)
      picture (r,effects) = aspect (R.window r) == Riding && null effects
      behind = R.awaitFocus desktop
  check "unfocused startup ignores pointer moves" (apply behind (move 594 320) == behind &&
      apply (apply behind (P.WindowFocusChanged True)) (move 434 320) == edge)
  check "new controls cannot intercept the same batch" (all (picture . quick desktop) [434,501,594] &&
      picture (quick level 594) && snd (quick level 501) == [R.Grab True] &&
      snd (quick edge 594) == [R.Fullscreen])
  check "dismissed controls cannot intercept the same batch" (picture (batch edge desktop (hit 501 320)))
  let first = Screen.initial size
      shown = Screen.afterFrame first size D.Controls G.FramePresented
      refresh = Screen.afterFrame shown size D.LevelOnly G.FrameDeferred
      clickOn frame = R.reduceOn (Screen.visibleAt frame size) size edge (hit 434 320)
  check "deferred refresh preserves the last presented controls"
    (Screen.pending refresh && Screen.visibleAt refresh size == D.Controls &&
     R.quiet (fst (clickOn refresh)) && not (Screen.pending shown))
  check "no targets before presentation or after loss of the surface"
    (all (picture . clickOn)
      [first, Screen.afterFrame first size D.Controls G.FrameDeferred,
       Screen.afterFrame shown size D.Controls G.FrameMinimized,
       Screen.afterFrame shown size D.Controls G.FrameRecreatePending,
       Screen.afterFrame shown (1200,675) D.Controls G.FrameDeferred] &&
       Screen.visibleAt shown (1200,675) == D.Clear)
  check "only the level" (display level == D.LevelOnly && R.volume level == 65 &&
        display (R.elapse 1400000000 level) == D.Clear && aspect (R.window (apply level (hit 594 320))) == Riding)
  check "listen or mute" (R.quiet (apply edge (hit 434 320)) && R.gainOf (apply (apply edge (press 0x4d)) (press 0x4d)) == R.gainOf edge)
  check "no almost-invisible targets" (aspect (R.window (apply (R.elapse 3570000000 desk) (hit 594 320))) == Riding)
  let (wide,full) = R.reduce size edge (hit 594 320)
      (small,back) = R.reduce size wide (press 27)
  check "enter and leave full screen" (full == [R.Fullscreen] && D.expanded (R.desk wide) &&
                                     back == full && not (D.expanded (R.desk small)))
  let (hold,grab) = R.reduce size edge (hit 501 320)
      wait = R.elapse 60000000000 hold
      dragged = apply wait (move (-100) 20)
      (end,dropIt) = R.reduce size dragged (P.WindowPointerButton P.PointerLeft False 999 20)
      (cancel,release) = R.reduce size wait (P.WindowFocusChanged False)
  check "hold the slider" (grab == [R.Grab True] && display wait == D.Controls && not (R.awake wait) &&
                           R.volume wait == 50 && R.volume dragged == 0 && R.volume end == 100 &&
                           dropIt == [R.Grab False,R.Save] && display (R.elapse 2200000000 end) == D.Clear)
  check "recover from zero" (R.gainOf (apply (apply edge (hit 461 320)) (press 0x4d)) > 0)
  check "interrupt the slider" (release == dropIt && display cancel == D.Clear &&
                                R.reduce size wait P.WindowPointerCaptureLost == (apply wait (press 27),[R.Save]) &&
                                snd (R.reduce size wait (P.WindowResized 800 600)) == release)
  check "background window" (apply cancel (move 434 320) == cancel &&
                             display (apply (apply cancel (P.WindowFocusChanged True)) (move 434 320)) == D.Controls)
  check "ride excludes tools" (all (\e -> R.reduce size moving e == (moving,[]))
    [move 594 320,wheel,press 0x4d,press 0x7a,press 0x26,press 0x28])
  check "return on the coast" (all (\e -> apply moving e == close)
    [hit 434 320,hit 594 320,hit 0 0,press 0x20,press 0x52,press 27])
  check "no flash while closing" (display (apply close (move 434 320)) == D.Clear)
  check "no reminder on return" (fmap display (R.recall (R.remember close)) == Just D.Clear &&
                          fmap display (R.recall "SR3 150000 88 50 True") == Just D.LevelOnly &&
                          fmap display (R.recall "SR3 150000 88 0 False") == Just D.LevelOnly)
  forM_ [size,(500,890),(768,432),(1200,675),(1408,792),(1600,632),(3840,2160)] $ \wh@(w,h) -> do
    let l = D.layout wh
        y = round (D.baseline l)
        (lo,hi) = D.track l
        at v px = D.select l v (round px,y)
        sound = D.speaker l
        screen = D.corners l
        s = D.scale l
    check "visible controls have room" (sound+22*s < lo-6*s && hi+6*s < screen-22*s &&
      screen+22*s < fromIntegral w && D.seal l > 26*s && D.seal l+26*s < sound-22*s &&
      D.baseline l > 23*s && D.baseline l+23*s < fromIntegral h && D.nearEdge l (0,y))
    check "endpoints" (map (at D.Controls) [D.seal l,sound,lo,hi,screen] ==
      [D.Travel,D.Sound,D.Volume 0,D.Volume 100,D.Full])
    check "nothing hidden" (all (\px -> D.select l D.Clear (px,y) == D.Travel) [0..w] &&
      at D.LevelOnly screen == D.Travel)
    let levels = [D.levelAt l px | px <- [0..w]]
    check "continuous increasing level" (D.levelAt l 0 == 0 && D.levelAt l w == 100 &&
      and (zipWith (\a b -> a <= b && b-a <= 2) levels (drop 1 levels)))
  check "release on focus loss" (aspect (R.window leave) == Desk)
  check "no other active controls" (R.remember close == R.remember leave && aspect (R.window close) == Desk)
  check "do not leave hidden targets" (aspect (R.window (apply desktop (hit 501 320))) == Riding)
  check "the desk sleeps" (not (R.awake desktop) && R.sleepMillis desktop > 1000)
  check "audio preserved" (R.gainOf moving == R.gainOf leave)
  check "bookmark" (fmap R.remember (R.recall (R.remember leave)) == Just (R.remember leave))
  check "bad bookmarks" (all ((== Nothing) . R.recall) ["", "SR2 -1 0 False", "SR2 1 104 True", "SR1 0 60 False"])
  let home = begin 0
      ride n = act Leave . advance n . act Click
      day = 86400000000000
      x = 20000000000
      stop = advance day . ride x
      split = (stop . stop . stop) home
  check "3 x 20 s" (watched split == 60000000000 && tide split line == tide (ride (3*x) home) line)
  check "zero is still" (begin (-99) == home && advance maxBound home == home)
  check "force work is idempotent" (act Leave (act Leave split) == split)
  check "same exposure when interrupted" (let w = advance 437500000 (act Click home) in openness w == openness (act Click w))
  check "no last-frame jump" (let w = advance x (act Click home) in tide w line == tide (advance day (act Leave w)) line)
  let travel = 9470632389900041
      note = 57734411404871917042
      mark = "SR3 " ++ show travel ++ " " ++ show (note :: Integer) ++ " 45 False"
  case R.recall mark of
    Just r -> do
      check "two clocks" (watched (R.window r)==travel && R.cursor r==note)
      check "resume at rest" (aspect (R.window r)==Desk && openness (R.window r)==0)
      check "music advances independently" (R.window (R.checkpoint (note+2048) r) == R.window r)
    _ -> fail "long position"
  check "legacy volume only" (fmap R.remember (R.recall "SR2 123456 32 True") == Just "SR3 0 0 32 True\n")
  check "damaged saves" (all ((==Nothing) . R.recall)
    ["SR3 0 -1 50 False","SR3 -1 0 90 True","SR3 4 5 101 True","SR3 4 5 0 No","SR3 1 0 3 True x"])
  let at = (`tide` line) . begin
      stays a b = key a == key b && abs (centre a - centre b) < 1e-4
      hiddenLeft s = centre s + spanPx s/2 < 0
      hiddenRight s = centre s - spanPx s/2 > 1600
  forM_ [1..2048] $ \serial -> do
    let moment = (serial*71000000000)-21300000000
        a = at (moment-1000)
        b = at (moment+1000)
        (n,r,g) = mood a
    check "island changes off stage" (hiddenLeft (west a) && hiddenRight (east b))
    check "prefetch" (following a == key (east b))
    check "no jump on transfer" (stays (east a) (west b))
    check "weather in bounds" (all (\v -> v>=0 && v<=1) [n,r,g])
    check "no weather cut" (abs (grove (light a)-grove (light b)) < 1e-5)
  forM_ [0..249] $ \n ->
    check "all landmarks" (sort [keyAt (12*n+i) `mod` 12 | i <- [0..11]] == [0..11])
  forM_ [0..1000] $ \i -> do
    let dt = i*1234567
        w = advance dt (act Click (begin (toInteger i)))
        rest = act Leave w
        paused = advance day rest
    check "held position" (watched paused == toInteger (i + dt))
    check "fractional" (openness w >= 0 && openness w <= 1 && openness paused == 0)
    check "no catch up" (watched (ride 41 paused) == watched paused + 41)
    check "partition" (advance dt (advance dt rest) == advance (2*dt) rest)
    check "round trip" (tide paused line == tide (begin (watched paused)) line)
  putStrLn "Bookmarks, controls, 1,001 interrupted rides, 2,048 island transfers and 250 circuits passed."
