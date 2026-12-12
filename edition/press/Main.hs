{-# LANGUAGE RankNTypes #-}

module Main (main) where

import Canvas (Sketch, clipped, render, translated)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import GameIO.Image (encodePng, rgbaImage)
import Shiomachi (bank, boat, ocean, outer, reeds, sky)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))

data Print = Print FilePath Int Int Double (forall s. Sketch s ())

prints :: [Print]
prints =
  [ Print "sky.png" 2400 1350 1.5 (sky >> ocean)
  , Print "cape.png" 1950 1080 1.5 bank
  , Print "village.png" 1220 720 1 (clipped 0 0 1220 620 outer >> boat 180 675)
  , Print "reeds.png" 1700 320 1 (translated 0 (-600) reeds)
  ]

main :: IO ()
main = do
  args <- getArgs
  output <- case args of
    [dir] -> pure dir
    _ -> die "Usage: printmaker OUTPUT-DIRECTORY"
  createDirectoryIfMissing True output
  forM_ prints $ \(Print name w h zoom drawing) -> do
    let path = output </> name
    image <- either (die . ((path ++ ": ") ++) . show) pure (rgbaImage w h (render w h zoom drawing))
    BS.writeFile path (encodePng image)
    putStrLn path
