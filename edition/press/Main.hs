{-# LANGUAGE RankNTypes #-}

module Main (main) where

import Canvas (Sketch, clipped, render, translated)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import GameIO.Image (encodePng, rgbaImage)
import Islands (island, train)
import Shiomachi (boat, ocean, outer, reeds, sky)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))

data Print = Print FilePath Int Int Double (forall s. Sketch s ()) | Atlas

prints :: [Print]
prints =
  [ Print "sky.png" 2400 1350 1.5 (sky >> ocean)
  , Atlas
  , Print "village.png" 1220 720 1 (clipped 0 0 1220 620 outer >> boat 180 675 >> translated 600 630 train)
  , Print "reeds.png" 1700 320 1 (translated 0 (-600) reeds)
  ]

main :: IO ()
main = do
  args <- getArgs
  output <- case args of
    [dir] -> pure dir
    _ -> die "Usage: printmaker OUTPUT-DIRECTORY"
  createDirectoryIfMissing True output
  let write name w h pixels = do
        let path = output </> name
        image <- either (die . ((path ++ ": ") ++) . show) pure (rgbaImage w h pixels)
        BS.writeFile path (encodePng image)
        putStrLn path
      -- Match a regenerated island byte for byte, even at antialiased edges.
      bake Atlas = write "atlas.png" 1024 1024 $
        BS.concat [render 1024 512 1 (island k) | k <- [0,1]]
      bake (Print name w h zoom drawing) = write name w h (render w h zoom drawing)
  forM_ prints bake
