module Main (main) where
import Playing (perform)
import Bridge (bridge)
import Shirt (shirt)
import Ferry (ferry)
import Seat (seat)
main :: IO ()
main = mapM_ perform [bridge, shirt, ferry, seat]
