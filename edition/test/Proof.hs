module Main where
import GameIO.Graphics
import Stillroom.Print
import Stillroom.Window
import System.Environment
import System.FilePath
import Control.Monad

main :: IO ()
main = do
  args <- getArgs
  let dir = case args of (x:_) -> x; [] -> "prints"
  withOffscreenRenderer $ \r -> withPress r (dir </>) $ \press -> do
    putStrLn (rendererAdapterName r)
    forM_ [("sun",3),("rain",194),("night",366),("cliff",224),("port",72),("paper",0::Integer)] $ \(name,t) -> do
      let window = if t==0 then begin 0 else advance (fromIntegral t * 1000000000) (act Click (begin 0))
          size = (1184,666)
      photograph r size (printAt press size window 0 []) (".build" </> name <.> "png")
