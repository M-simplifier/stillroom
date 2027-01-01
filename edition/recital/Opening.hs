-- The complete first two pages, with exact frame positions, for Aya.
module Main (main) where

import Stillroom.Score.Writing (Note (..), page)

main :: IO ()
main = mapM_ write (page 0 ++ page 1)
  where
    write (Note at hand key held touch) =
      putStrLn (unwords [show hand, show at, show key, show held, show touch])
