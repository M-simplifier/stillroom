module Stillroom.Print (Press, withPress, printAt, photograph) where

import Control.Exception (bracket)
import Data.ByteString qualified as BS
import GameIO.Graphics
import GameIO.Graphics.Screen
import GameIO.Image qualified as I
import Stillroom.Light (expose)
import Stillroom.Route
import Stillroom.Window

data Press = Press !(Screen Exposure)
data Exposure = Exposure !Vec4 !Vec4 !Vec4 !Vec4

withPress :: Renderer -> (String -> FilePath) -> (Press -> IO a) -> IO a
withPress r path use =
  plate "sky" $ \base ->
  plate "cape" $ \cape ->
  plate "village" $ \island ->
  plate "reeds" $ \rushes ->
  let film = expose <$> sampler (const base) <*> sampler (const cape)
             <*> sampler (const island) <*> sampler (const rushes)
             <*> parameter (\(Exposure v _ _ _) -> v)
             <*> parameter (\(Exposure _ v _ _) -> v)
             <*> parameter (\(Exposure _ _ v _) -> v)
             <*> parameter (\(Exposure _ _ _ v) -> v)
  in withScreen r film (use . Press)
  where
    plate name = bracket (load name) (destroyTexture r)
    load name = do
      bytes <- BS.readFile (path (name ++ ".png"))
      image <- either (fail . show) pure (I.decodeImage bytes)
      let (w,h) = I.imageSize image
      createTextureRGBA8With r Linear w h (I.imageRGBA image)

exposure :: (Int,Int) -> Window -> Float -> Exposure
exposure (w,h) window menu =
  let Route movement sun wind phase = tide window line
      Crossing cape village boat _ post grass = movement
      scale = min (max (fromIntegral w/1600) (fromIntegral h/900)) (fromIntegral w/1060)
      width = fromIntegral w/scale
      height = fromIntegral h/scale
      delta = height-900
      v a b c d = Vec4 (realToFrac a) (realToFrac b) (realToFrac c) (realToFrac d)
  in Exposure (Vec4 ((1600-width)/2) (-delta*0.46) width height)
              (v phase (openness window) wind (night sun))
              (v cape village boat post)
              (Vec4 (realToFrac (shower sun)) (delta*0.54) (realToFrac grass) menu)

printAt :: Press -> (Int,Int) -> Window -> Float -> [OverlayBatch] -> Frame
printAt (Press lens) size window menu lettering =
  Frame (Color 0.08 0.18 0.22 1) [] (screenBatch lens size (exposure size window menu) : lettering)

photograph :: Renderer -> (Int,Int) -> Frame -> FilePath -> IO ()
photograph r (w,h) frame path =
  bracket (createRenderTarget r RGBA8 w h) (destroyRenderTarget r) $ \target -> do
    FramePixels x y pixels <- renderOffscreenReadback r [RenderPass target frame] target
    image <- either (fail . show) pure (I.rgbaImage x y pixels)
    BS.writeFile path (I.encodePng image)
