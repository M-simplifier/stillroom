-- | Two shores on the GPU, one on the way. The worker only paints into
-- memory. All transfers and retirement stay on the renderer's thread.
module Stillroom.Print (Press, withPress, restore, printAt, photograph) where

import Canvas (render)
import Control.Concurrent
import Control.Exception
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.IORef
import GameIO.Graphics
import GameIO.Graphics.Screen
import GameIO.Image qualified as I
import Islands (island)
import Stillroom.Light (expose)
import Stillroom.Route
import Stillroom.Window

type Pending = (Int, ThreadId, MVar (Either SomeException BS.ByteString))
data Press = Press !Renderer !(Screen Exposure) !(IORef [(Int, Texture)]) !(IORef (Maybe Pending))
data Exposure = Exposure
  { leftBank :: !Texture, rightBank :: !Texture
  , view :: !Vec4, clock :: !Vec4, air :: !Vec4, traffic :: !Vec4
  , one :: !Vec4, two :: !Vec4, season :: !Vec4
  }

withPress :: Renderer -> (String -> FilePath) -> (Press -> IO a) -> IO a
withPress r path use = do
  let load name w h = do
        bytes <- BS.readFile (path (name ++ ".png"))
        image <- either (fail . show) pure (I.decodeImage bytes)
        unless (I.imageSize image == (w,h)) (fail ("Unexpected dimensions for " ++ name))
        pure (I.imageRGBA image)
      texture = createTextureRGBA8With r Linear
      plate make = bracket make (destroyTexture r)
      details = do
        town <- load "village" 1220 720
        flax <- load "reeds" 1700 320
        let row y = BS.take (1220*4) (BS.drop (y*1220*4) town) <> BS.replicate (480*4) 0
        texture 1700 1040 (BS.concat (map row [0..719] ++ [flax]))
      release (banks,jobs) = do
        readIORef jobs >>= cancel
        readIORef banks >>= mapM_ (destroyTexture r . snd)
  plate (load "sky" 2400 1350 >>= texture 2400 1350) $ \base ->
    plate details $ \small -> do
      let film = expose <$> sampler (const base) <*> sampler leftBank
                        <*> sampler rightBank <*> sampler (const small)
                        <*> parameter view <*> parameter clock <*> parameter air
                        <*> parameter traffic <*> parameter one <*> parameter two <*> parameter season
      withScreen r film $ \lens ->
        bracket ((,) <$> newIORef [] <*> newIORef Nothing) release $ \(banks,jobs) -> do
          atlas <- load "atlas" 1024 1024
          let (a,b) = BS.splitAt (1024*512*4) atlas
          upload r banks 0 a
          upload r banks 1 b
          use (Press r lens banks jobs)

cancel :: Maybe Pending -> IO ()
cancel = mapM_ (\(_,thread,_) -> killThread thread)

upload :: Renderer -> IORef [(Int,Texture)] -> Int -> BS.ByteString -> IO ()
upload r banks k pixels = mask_ $ do
  tex <- createTextureRGBA8With r Linear 1024 512 pixels
  modifyIORef' banks ((k,tex):)

drawIsland :: Int -> IO BS.ByteString
drawIsland k = evaluate (render 1024 512 1 (island k))

prepare :: Press -> Route -> Bool -> IO (Texture,Texture)
prepare (Press r _ banks jobs) route moving = do
  let i = key (west route)
      j = key (east route)
      k = following route
      fetch n = do
        stored <- readIORef banks
        case lookup n stored of
          Just tex -> pure tex
          Nothing -> do
            pending <- readIORef jobs
            pixels <- case pending of
              Just (p,_,result) | p == n -> readMVar result >>= either throwIO pure
              _ -> drawIsland n
            upload r banks n pixels
            fetch n
  pair <- (,) <$> fetch i <*> fetch j
  stored <- readIORef banks
  when (length stored > 2) $ mask_ $ do
    let keep (n,_) = n == i || n == j
    mapM_ (destroyTexture r . snd) (filter (not . keep) stored)
    writeIORef banks (filter keep stored)
  pending <- readIORef jobs
  when (moving && maybe True (\(p,_,_) -> p /= k) pending) $ mask_ $ do
    cancel pending
    result <- newEmptyMVar
    thread <- forkIOWithUnmask $ \run -> try (run (drawIsland k)) >>= putMVar result
    writeIORef jobs (Just (k,thread,result))
  pure pair

-- Prepare the initial view before playback. For a stop just before an
-- exchange, finish that one painting as well, even on an immediate click.
restore :: Press -> Window -> IO ()
restore press@(Press _ _ _ jobs) window = do
  let route = tide window line
      imminent = centre (west route) < -649
  _ <- prepare press route imminent
  when imminent $ do
    pending <- readIORef jobs
    case pending of
      Just (_,_,result) -> readMVar result >>= either throwIO (const (pure ()))
      Nothing -> pure ()

printAt :: Press -> (Int,Int) -> Window -> Float -> [OverlayBatch] -> IO Frame
printAt press@(Press _ lens _ _) size@(w,h) window menu lettering = do
  let route = tide window line
      sky = light route
      scale = min (max (fromIntegral w/1600) (fromIntegral h/900)) (fromIntegral w/1060)
      width = fromIntegral w/scale
      height = fromIntegral h/scale
      delta = height-900
      v :: Double -> Double -> Double -> Double -> Vec4
      v a b c d = Vec4 (realToFrac a) (realToFrac b) (realToFrac c) (realToFrac d)
      marker s = case key s `mod` 12 of
        0 -> 1  -- lighthouse
        2 -> -1 -- railway cutting
        _ -> 0
      bank s = v (centre s) (waterline s) (spanPx s) (marker s)
  (a,b) <- prepare press route (aspect window == Riding)
  let exposure = Exposure a b (Vec4 ((1600-width)/2) (-delta*0.46) width height)
        (v (seaAngle route) (openness window) (breeze route) (night sky))
        (Vec4 (realToFrac (shower sky)) (delta*0.54) (realToFrac (grassX route)) menu)
        (v (hamletX route) (ferryX route) (ferryY route) (postX route))
        (bank (west route)) (bank (east route))
        (v (elevation sky) (azimuth sky) (grove sky) (rainTime route))
  pure (Frame (Color 0.08 0.18 0.22 1) [] (screenBatch lens size exposure : lettering))

photograph :: Renderer -> (Int,Int) -> Frame -> FilePath -> IO ()
photograph r (w,h) frame path =
  bracket (createRenderTarget r RGBA8 w h) (destroyRenderTarget r) $ \target -> do
    FramePixels x y pixels <- renderOffscreenReadback r [RenderPass target frame] target
    image <- either (fail . show) pure (I.rgbaImage x y pixels)
    BS.writeFile path (I.encodePng image)
