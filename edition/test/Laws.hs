module Main where
import GameIO.Platform qualified as P
import Stillroom.Room qualified as R
import Stillroom.Desk qualified as D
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
      close = apply moving (hit 406 318)
      desktop = R.elapse 10000000000 desk
  check "small click" (D.select size (386,318) == D.Volume 51)
  check "fullscreen button" (D.select size (452,318) == D.Full)
  check "release on focus loss" (aspect (R.window leave) == Desk)
  check "no other active controls" (R.remember close == R.remember leave && aspect (R.window close) == Desk)
  check "do not leave hidden targets" (aspect (R.window (apply desktop (hit 406 318))) == Riding)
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
