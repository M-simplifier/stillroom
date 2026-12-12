module Main where
import GameIO.Platform qualified as P
import Stillroom.Room qualified as R
import Stillroom.Desk qualified as D
import Stillroom.Window
import Stillroom.Route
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
  check "small click" (D.select size (406,318) == D.Next)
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
  check "all chapters" (map (chapterAt . (*1e-9) . fromInteger . nextChapter) [0,193,366] == [Rain,Moon,Sun])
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
  putStrLn "15 boundary cases and 5,005 checks over interrupted journeys passed."
