{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RankNTypes #-}

module Canvas
  ( Sketch, Paint, Color, Point, render
  , rgb, rgba, ink, wash, vertical, horizontal, glow
  , box, oval, shape, line
  , opacity, translated, clipped, seed, random, range, pick, steps
  ) where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT, ask, local, runReaderT)
import Data.Array.ST (STUArray, newArray, readArray, runSTUArray, writeArray)
import Data.Array.Unboxed ((!))
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.ByteString qualified as BS
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import Data.Word (Word32, Word64)

type Point = (Double, Double)
type Sketch s = ReaderT (Canvas s) (ST s)

data Color = Color !Double !Double !Double !Double

data Paint
  = Solid !Color
  | Linear !Axis !Double !Double !(NonEmpty (Double, Color))
  | Radial !Double !Double !Double !Color

data Axis = Across | Down

data Rect = Rect !Double !Double !Double !Double

data Canvas s = Canvas
  { pixels :: !(STUArray s Int Word64)
  , coverage :: !(STUArray s Int Double)
  , stride :: !Int
  , scale :: !Double
  , left :: !Double
  , top :: !Double
  , crop :: !Rect
  , alpha :: !Double
  , randomState :: !(STRef s Word32)
  }

render :: Int -> Int -> Double -> (forall s. Sketch s ()) -> BS.ByteString
render w h zoom drawing = fst (BS.unfoldrN (4 * w * h) nextByte (0 :: Int))
  where
    bitmap = runSTUArray $ do
      surface <- newArray (0, w * h - 1) 0
      row <- newArray (0, w - 1) 0
      rng <- newSTRef 12
      let canvas = Canvas surface row w zoom 0 0 (Rect 0 0 (fromIntegral w) (fromIntegral h)) 1 rng
      runReaderT drawing canvas
      pure surface
    nextByte i = Just (fromIntegral value, i + 1)
      where
        pixel = bitmap ! quot i 4
        channel = fromIntegral (shiftR pixel (16 * (i .&. 3)) .&. 65535) :: Int
        a = fromIntegral (shiftR pixel 48) :: Int
        value
          | i .&. 3 == 3 = quot (a + 128) 257
          | a < 129 = 0
          | otherwise = min 255 (quot (channel * 255 + quot a 2) a)

rgb :: Word32 -> Color
rgb value = rgba (shiftL value 8 .|. 255)

rgba :: Word32 -> Color
rgba value = Color (component 24) (component 16) (component 8) (component 0)
  where
    component n = fromIntegral (shiftR value n .&. 255) / 255

ink, wash :: Word32 -> Paint
ink = Solid . rgb
wash = Solid . rgba

vertical, horizontal :: Double -> Double -> NonEmpty (Double, Color) -> Paint
vertical = Linear Down
horizontal = Linear Across

glow :: Double -> Double -> Double -> Word32 -> Sketch s ()
glow x y r color = box (x-r) (y-r) (2*r) (2*r) (Radial x y r (rgba color))

opacity :: Double -> Sketch s a -> Sketch s a
opacity a = local (\canvas -> canvas { alpha = alpha canvas * a })

translated :: Double -> Double -> Sketch s a -> Sketch s a
translated x y = local $ \canvas ->
  let (dx, dy) = toPixel canvas (x, y)
  in canvas { left = dx, top = dy }

clipped :: Double -> Double -> Double -> Double -> Sketch s a -> Sketch s a
clipped x y w h = local $ \canvas ->
  let (x0, y0) = toPixel canvas (x, y)
      (x1, y1) = toPixel canvas (x+w, y+h)
  in canvas { crop = intersect (crop canvas) (Rect x0 y0 x1 y1) }

seed :: Word32 -> Sketch s ()
seed value = ask >>= \canvas -> lift (writeSTRef (randomState canvas) value)

random :: Sketch s Double
random = do
  canvas <- ask
  lift $ do
    old <- readSTRef (randomState canvas)
    let !next = 1664525 * old + 1013904223
    writeSTRef (randomState canvas) next
    pure (fromIntegral next / 4294967296)

range :: Double -> Double -> Sketch s Double
range a b = (\u -> a + (b-a)*u) <$> random

pick :: NonEmpty a -> Sketch s a
pick choices@(first :| rest) = do
  i <- floor . (* fromIntegral (length choices)) <$> random
  pure (select first rest i)
  where
    select value _ 0 = value
    select _ (value : more) i = select value more (i-1 :: Int)
    select value [] _ = value

steps :: Double -> Double -> Sketch s Double -> (Double -> Sketch s ()) -> Sketch s ()
steps first end advance draw = go first
  where
    go x = when (x < end) $ do
      draw x
      dx <- advance
      go (x+dx)

box :: Double -> Double -> Double -> Double -> Paint -> Sketch s ()
box x y w h paint = do
  canvas <- ask
  let (x0, y0) = toPixel canvas (x, y)
      (x1, y1) = toPixel canvas (x+w, y+h)
      Rect cx0 cy0 cx1 cy1 = intersect (crop canvas) (Rect x0 y0 x1 y1)
      sample = samplePaint canvas paint
  lift $ when (cx0 < cx1 && cy0 < cy1) $
    forInt (floor cy0) (ceiling cy1) $ \row -> do
      let !height = overlap row cy0 cy1
      forInt (floor cx0) (ceiling cx1) $ \col ->
        blend canvas col row (height * overlap col cx0 cx1) (sample col row)

oval :: Double -> Double -> Double -> Double -> Paint -> Double -> Sketch s ()
oval x y width height paint angle = do
  canvas <- ask
  let (cx, cy) = toPixel canvas (x, y)
      rx = width * scale canvas
      ry = height * scale canvas
      co = cos angle
      si = sin angle
      varX = (rx*co) * (rx*co) + (ry*si) * (ry*si)
      varY = (rx*si) * (rx*si) + (ry*co) * (ry*co)
      extentX = sqrt varX
      extentY = sqrt varY
      slope = (rx*rx - ry*ry) * co * si / varY
      halfWidth = rx * ry / extentY
      spans py
        | abs unitY >= 1 = []
        | otherwise = [(center-radius, center+radius)]
        where
          dy = py-cy
          unitY = dy / extentY
          center = cx + slope*dy
          radius = halfWidth * sqrt (1-unitY*unitY)
  when (rx > 0 && ry > 0) $
    lift $ drawSpans canvas paint (Rect (cx-extentX) (cy-extentY) (cx+extentX) (cy+extentY)) spans

line :: Double -> Double -> Double -> Double -> Paint -> Double -> Sketch s ()
line x y x1 y1 paint thickness =
  when (distance > 0) $
    shape [(x+nx,y+ny), (x1+nx,y1+ny), (x1-nx,y1-ny), (x-nx,y-ny)] paint
  where
    dx = x1-x
    dy = y1-y
    distance = sqrt (dx*dx + dy*dy)
    nx = -dy * thickness / (2*distance)
    ny = dx * thickness / (2*distance)

shape :: [Point] -> Paint -> Sketch s ()
shape [] _ = pure ()
shape (first : rest) paint = do
  canvas <- ask
  let p@(x, y) = toPixel canvas first
      points = map (toPixel canvas) rest
      bounds = foldl' enclose (Rect x y x y) points
      edges = zip (p:points) (points ++ [p])
      spans row = fillSpans (sortOn fst [crossing | edge <- edges, Just crossing <- [crosses row edge]])
  lift $ drawSpans canvas paint bounds spans
  where
    enclose (Rect x0 y0 x1 y1) (x,y) = Rect (min x0 x) (min y0 y) (max x1 x) (max y1 y)

crosses :: Double -> (Point, Point) -> Maybe (Double, Int)
crosses y ((x0,y0),(x1,y1))
  | y0 <= y && y < y1 = Just (x, 1)
  | y1 <= y && y < y0 = Just (x, -1)
  | otherwise = Nothing
  where
    x = x0 + (x1-x0) * (y-y0) / (y1-y0)

fillSpans :: [(Double, Int)] -> [(Double, Double)]
fillSpans = go 0 0
  where
    go _ _ [] = []
    go !winding !start ((x, delta):rest)
      | winding == 0 = go delta x rest
      | winding + delta == 0 = (start,x) : go 0 x rest
      | otherwise = go (winding+delta) start rest

drawSpans :: Canvas s -> Paint -> Rect -> (Double -> [(Double, Double)]) -> ST s ()
drawSpans canvas paint bounds spans = when (x0 < x1 && y0 < y1) $
  forInt (floor y0) (ceiling y1) $ \row -> do
    forInt start end $ \col -> writeArray scratch col 0
    let rowLow = max y0 (fromIntegral row)
        rowHigh = min y1 (fromIntegral row+1)
        sampleHeight = (rowHigh-rowLow) / 8
    forInt 0 8 $ \subrow ->
      forM_ (spans (rowLow + (fromIntegral subrow+0.5)*sampleHeight)) $ \(lo, hi) -> do
        let xLow = max x0 lo
            xHigh = min x1 hi
        when (xLow < xHigh) $
          forInt (floor xLow) (ceiling xHigh) $ \col -> do
            covered <- readArray scratch col
            writeArray scratch col (covered + sampleHeight * overlap col xLow xHigh)
    forInt start end $ \col -> do
      area <- readArray scratch col
      when (area > 0) $ blend canvas col row area (sample col row)
  where
    Rect x0 y0 x1 y1 = intersect (crop canvas) bounds
    start = floor x0
    end = ceiling x1
    scratch = coverage canvas
    sample = samplePaint canvas paint

samplePaint :: Canvas s -> Paint -> Int -> Int -> Color
samplePaint _ (Solid color) = \_ _ -> color
samplePaint canvas (Linear axis from to stops) = \col row ->
  let unit = case axis of
        Across -> (fromIntegral col+0.5-left canvas) / scale canvas
        Down -> (fromIntegral row+0.5-top canvas) / scale canvas
  in gradient ((unit-from)/(to-from)) stops
samplePaint canvas (Radial x y radius (Color r g b a)) = \col row ->
  let dx = (fromIntegral col+0.5-left canvas) / scale canvas-x
      dy = (fromIntegral row+0.5-top canvas) / scale canvas-y
      progress = clamp ((sqrt (dx*dx+dy*dy)-1)/(radius-1))
  in Color r g b (a*(1-progress))

gradient :: Double -> NonEmpty (Double, Color) -> Color
gradient t ((n, color):|rest)
  | t <= n = color
  | otherwise = advance n color rest
  where
    advance _ from [] = from
    advance n0 from ((n1, to) : more)
      | t <= n1 = interpolate ((t-n0)/(n1-n0)) from to
      | otherwise = advance n1 to more

interpolate :: Double -> Color -> Color -> Color
interpolate t (Color r0 g0 b0 a0) (Color r1 g1 b1 a1) =
  Color (mix r0 r1) (mix g0 g1) (mix b0 b1) (mix a0 a1)
  where
    mix a b = a+(b-a)*t

-- Premultiplied source-over, with 16 bits per channel until export.
blend :: Canvas s -> Int -> Int -> Double -> Color -> ST s ()
blend canvas col row area (Color r g b a) = when (sourceA > 0) $ do
  old <- if sourceA >= 1 then pure 0 else readArray (pixels canvas) i
  let slot shift source =
        let destination = shiftR old shift .&. 65535
            value = floor (source*65535 + (1-sourceA)*fromIntegral destination + 0.5) :: Word64
        in shiftL value shift
      pixel = slot 0 (r*sourceA) .|. slot 16 (g*sourceA)
           .|. slot 32 (b*sourceA) .|. slot 48 sourceA
  writeArray (pixels canvas) i pixel
  where
    sourceA = clamp (a * alpha canvas * area)
    i = row * stride canvas + col

intersect :: Rect -> Rect -> Rect
intersect (Rect x0 y0 x1 y1) (Rect a0 b0 a1 b1) =
  Rect (max x0 a0) (max y0 b0) (min x1 a1) (min y1 b1)

toPixel :: Canvas s -> Point -> Point
toPixel canvas (x, y) = (left canvas + x*scale canvas, top canvas + y*scale canvas)

clamp :: Double -> Double
clamp = max 0 . min 1

overlap :: Int -> Double -> Double -> Double
overlap i lo hi = min hi (fromIntegral i+1) - max lo (fromIntegral i)

forInt :: Monad m => Int -> Int -> (Int -> m ()) -> m ()
forInt from to action = go from
  where
    go !i
      | i < to = action i >> go (i+1)
      | otherwise = pure ()
