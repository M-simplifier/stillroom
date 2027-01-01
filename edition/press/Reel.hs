-- | Render segments of the actual window to standard output as raw RGBA.
-- From edition, pipe the result into an encoder. No audio device required.
module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import GameIO.Graphics qualified as G
import Stillroom.Print (withPress, printAt)
import Stillroom.Window (Action (Click), act, advance, begin)
import System.FilePath ((</>))
import System.IO (hSetBinaryMode, stdout)

main :: IO ()
main = do
  hSetBinaryMode stdout True
  let width = 1280
      height = 720
      rate = 24
      sections = [0,119,326,716] :: [Integer]
  G.withOffscreenRenderer $ \r -> withPress r ("prints" </>) $ \press ->
    bracket (G.createRenderTarget r G.RGBA8 width height) (G.destroyRenderTarget r) $ \target ->
      forM_ sections $ \seconds -> forM_ [0..10*rate-1] $ \n -> do
        let ns = seconds*1000000000 + n*1000000000 `div` rate
            window = advance (fromIntegral ns) (act Click (begin 0))
        frame <- printAt press (width,height) window 0 []
        G.FramePixels _ _ pixels <- G.renderOffscreenReadback r [G.RenderPass target frame] target
        BS.hPut stdout pixels
