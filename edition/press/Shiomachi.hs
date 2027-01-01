module Shiomachi (sky, ocean, outer, reeds, boat) where

import Canvas
import Control.Monad (replicateM_, when)
import Data.Bits (shiftR, xor)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Word (Word32)

-- The quiet light under the moving sun and the distant headland.
sea, light :: Double
sea = 499
light = 1087

sky :: Sketch s ()
sky = do
  box 0 0 1600 (sea+4) $
    gradient 0 sea ((0,0x347990) :| [(0.27,0x72adbb),(0.60,0xf6cfac),(0.86,0xffb985),(1,0xffeab9)])
  glow light 332 609 0xffedb95b
  opacity 0.45 $ do
    cloud 1220 127 460 101 49 0xcc9e92
    cloud (-222) 185 776 62 72 0xc68984
  opacity 0.91 $ do
    cloud (-170) 312 912 147 28 0xdd9080
    cloud 287 347 660 58 56 0xefab89
    cloud 1214 332 700 122 15 0xce8883
  opacity 0.8 $ do
    cloud 645 231 345 17 181 0xffcca0
    cloud 792 387 484 10 79 0xffd7a0
  seed 111
  replicateM_ 136 $ do
    x <- range (-40) 1640
    y <- range 150 447
    w <- range 11 136
    h <- range 0.19 1.27
    oval x y w h (wash 0xfff0c446) (-0.012)
  mountains 490 86 250 139 (gradient 382 501 ((0,0xc6918b) :| [(1,0xf8c492)])) 64
  mountains 515 95 240 44 (gradient 398 502 ((0,0x917e84) :| [(1,0xe8b69b)])) 60
  mountains 509 94 203 90 (gradient 388 500 ((0,0x577384) :| [(1,0xbc9791)])) 54
  mountains 537 102 290 301 (gradient 398 501 ((0,0x406578) :| [(1,0x88838b)])) 37
  box 0 496 1600 3 (wash 0xffd69e66)

cloud :: Double -> Double -> Double -> Double -> Word32 -> Word32 -> Sketch s ()
cloud x y w h salt shade = do
  seed salt
  shape (upper ++ lower) $
    gradient (y-h) (y+2) ((0,0xfff8de) :| [(0.32,0xffedce),(1,shade)])
  replicateM_ 190 $ do
    a <- random
    let height = outline a
    r <- (* min h (height*1.4)) <$> range 0.035 0.16
    when (height >= 0.8) $ do
      width <- (*r) <$> range 1.1 2.8
      oval (x+a*w) (y-height+r*0.54) width r (wash 0xfff4d740) (-0.065)
  replicateM_ 115 $ do
    a <- random
    down <- random
    width <- range 2 (w*0.09)
    height <- range 0.6 2.9
    color <- wash <$> pick (0xffffe526 :| [0xd4867015,0xffce9d26])
    dab (x+a*w) (y-outline a*down*0.67) width height color
  replicateM_ 21 $ do
    across <- range (-0.13) 1.15
    down <- range (-9) 12
    width <- range 7 (w*0.18)
    height <- range 0.3 2.5
    oval (x+across*w) (y+down) width height (wash 0xfff6db65) (-0.013)
  where
    n = fromIntegral salt
    outline a = h * (max 0 (sin (pi*a)) ** 0.68) * (0.8 + 1.24*terrain (n+3*a) + 0.48*terrain (14*a+n))
    upper = [(x+i,y-outline (i/w)) | i <- takeWhile (<w) [0,2..]]
    lower = [(x+i,y+2+h*0.065*terrain (i/40)) | i <- takeWhile (>0) [w,w-7..]]

mountains :: Double -> Double -> Double -> Double -> Paint -> Double -> Sketch s ()
mountains y amplitude scale salt paint opening =
  shape ((-5,sea+5) : ridge ++ [(1610,sea+6)]) paint
  where
    ridge = [(x, altitude x) | x <- [-5,-3..1609]]
    altitude x =
      let envelope = max 0 (0.54 + 0.5*cos ((x+salt)*0.0035))
      in y-amplitude*(0.33+envelope*0.42+terrain (x/scale+salt))
           + opening*exp (negate (square ((x-light)/240)))

ocean :: Sketch s ()
ocean = do
  box 0 sea 1600 410 $ gradient sea 900
    ((0,0xf9c593) :| [(0.045,0xdcac89),(0.17,0x83a5a5),(0.53,0x377b86),(1,0x114956)])
  seed 481
  replicateM_ 5800 $ do
    depth <- (**1.7) <$> random
    x <- range (-10) 1610
    w <- (*(0.49+depth)) <$> range 3 54
    a <- range 0.12 0.45
    b <- range 0.2 1
    color <- wash <$> pick (0xffead333 :| [0x16455626,0xffe3a62a,0x173f521b])
    angle <- range (-0.013) 0.013
    oval x (sea+depth*403) w (a+depth*b) color angle

pine :: Double -> Double -> Double -> Paint -> Sketch s ()
pine x y h paint = do
  lean <- (*h) <$> range (-0.29) 0.29
  line x y (x+lean) (y-h) paint (max 0.6 (h*0.035))
  replicateM_ 8 $ do
    a <- range 0.41 1
    r <- (*h) <$> range 0.07 0.185
    shift <- (*h) <$> range (-0.14) 0.14
    let trunkX = x+lean*a
        branchY = y-h*a
        tx = trunkX+shift
    line trunkX (branchY+3) tx branchY paint 1
    angle <- range (-0.5) 0.45
    oval tx branchY (r*1.42) (r*0.77) paint angle
    dab (tx+0.63*r) (branchY-r*0.53) (r*0.89) (r*0.48) paint

cottage :: Double -> Double -> Double -> Sketch s ()
cottage x y w = do
  box x (y-14) w 14 (ink 0xe6c7a4)
  box x (y-14) (w*0.67) 14 (ink 0x748184)
  shape [(x-5,y-13),(x+3,y-23),(x+w-6,y-23),(x+w+3,y-13)] (ink 0xa85235)
  box x (y-15) w 2 (ink 0x493e3c)
  steps 4 w (pure 11) $ \k -> box (x+k) (y-11) 4 6 (ink 0x304658)

outer :: Sketch s ()
outer = do
  seed 137
  shape ((12,570) : [(x,coast x) | x <- [12,15..1209]] ++ [(1210,570)]) $
    gradient 265 570 ((0,0x304b58) :| [(1,0x646270)])
  replicateM_ 780 $ do
    x <- (*1200) <$> random
    z <- range (coast x+12) 570
    when (z < 564) $ do
      dx <- range (-27) 41
      dy <- range 11 85
      color <- wash <$> pick (0x4045534d :| [0x263e4e61,0xffcf8c23])
      width <- range 2 17
      line x z (x+dx) (min (z+dy) 570) color width
  steps 50 1145 (pure 5) $ \x -> do
    h <- range 6 32
    pine x (coast x+9) h (ink 0x344955)
  steps 102 1100 (range 18 53) $ \x -> do
    y <- range 545 565
    cottage x y 30
  replicateM_ 380 $ do
    x <- (*1200) <$> random
    u <- square <$> random
    w <- range 2 64
    dab x (570+u*36) w 1 (wash 0x4047587f)
  where
    coast x = 569-252*sin (x*pi/1210)**1.52*(1+0.82*terrain (x/219+84))

reeds :: Sketch s ()
reeds = do
  seed 532
  steps 0 1700 (pure 1.1) $ \x -> do
    let h = 52+490*max 0 (terrain (x/210+49))**1.2+26*sin (x/170)
    y <- (\u -> 897-h*u) <$> random
    dx <- range 4 55
    color <- ink <$> pick (0x0b2b31 :| [0x153736,0x104144,0x28463a,0x263d32])
    shape [(x-7,922),(x+dx*0.27,y+19),(x+dx,y),(x+dx*0.27+3,y+22),(x+3,924)] color
    hasSeedHead <- (<0.28) <$> random
    when hasSeedHead $ do
      line x (y+41) (x+dx) (y-20) color 1.5
      size <- range 4 10
      straw <- ink <$> pick (0xcfa15f :| [0x7a7243,0xa7884d])
      oval (x+dx+4) (y-24) size 2 straw (-0.88)

boat :: Double -> Double -> Sketch s ()
boat x y = translated x y $ do
  shape [(-39,-7),(38,-7),(34,-1),(-29,-1)] (ink 0x3d5358)
  box (-21) (-14) 40 7 (ink 0xffdfb2)
  box (-15) (-18) 18 4 (ink 0xeed4b4)
  box (-20) (-12) 37 2 (ink 0x5e6d72)
  line 6 (-16) 6 (-30) (ink 0x6d6158) 1.5
  box (-12) (-23) 6 5 (ink 0xb35134)
  replicateM_ 15 $ do
    u <- range (-42) 109
    v <- range (-0.3) 5
    w <- range 12 55
    dab u v w 0.67 (wash 0xfff9d9af)
  replicateM_ 20 $ do
    u <- range (-20) 33
    v <- range 1 14
    w <- range 1 17
    dab u v w 0.51 (wash 0x4a596762)

dab :: Double -> Double -> Double -> Double -> Paint -> Sketch s ()
dab x y w h color = oval x y w h color 0

gradient :: Double -> Double -> NonEmpty (Double, Word32) -> Paint
gradient y1 y2 = vertical y1 y2 . fmap (fmap rgb)

square :: Double -> Double
square x = x*x

terrain :: Double -> Double
terrain x = noise x*0.57 + noise (x*2.1+31)*0.26 + noise (x*5.5+68)*0.125
          + noise (x*13.1+119)*0.06 + noise (x*29.2+323)*0.035

noise :: Double -> Double
noise x = (a-0.5) + (b-a)*u*u*(3-2*u)
  where
    i = floor x :: Int
    u = x-fromIntegral i
    a = hash (fromIntegral i)
    b = hash (fromIntegral (i+1))

hash :: Word32 -> Double
hash i = fromIntegral (mix 16 b) / 4294967296
  where
    a = mix 16 i * 0x7feb352d
    b = mix 15 a * 0x846ca68b
    mix n v = xor v (shiftR v n)
