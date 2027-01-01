-- | Twelve shores seen from the inland line. Each is drawn on a
-- transparent 1024 by 512 plate. The sea meets the stones at y = 475.
module Islands (island, train) where

import Ametsuchi.Botany qualified as Botany
import Ametsuchi.Field qualified as Field
import Ametsuchi.Masonry qualified as Masonry
import Ametsuchi.Types (V3 (..))
import Canvas
import Control.Monad (forM_, replicateM_, when)
import Data.Bits (shiftR, xor)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Word (Word32, Word64)

-- The route determines the subject. Changing the circuit changes the
-- ridges, the plants and the life of the village within that composition.
island :: Int -> Sketch s ()
island i = clipped 21 21 982 (sea+5-21) $ do
  let (circuit, subject) = i `divMod` 12
      bits = fromIntegral circuit :: Word64
      salt = fromIntegral (bits `xor` ((bits `shiftR` 32)*0x85ebca6b))
  seed (0x2fcb951b + salt * 0x9e3779b9 + fromIntegral subject * 17077)
  _ <- random
  _ <- random
  case subject of
    0 -> lantern
    1 -> fishing
    2 -> crossing
    3 -> mills
    4 -> needles
    5 -> observatory
    6 -> sanctuary
    7 -> shipyard
    8 -> belfry
    9 -> cascade
    10 -> glasshouse
    _ -> ferry

sea :: Double
sea = 475

fade :: Double -> Double -> Word32 -> Word32 -> Paint
fade y z a b = vertical y z ((0,rgb a) :| [(1,rgb b)])

roundel :: Double -> Double -> Double -> Paint -> Sketch s ()
roundel x y r p = oval x y r r p 0

-- An uneven dab with one rounded end and a dry, split tip.
dab :: Double -> Double -> Double -> Double -> Paint -> Sketch s ()
dab x y w h p = do
  tip <- range (-0.42) 0.42
  shape [(x-w,y+h*tip),(x-w*0.68,y-h*0.5),(x+w*0.21,y-h*0.8),
         (x+w,y-h*tip),(x+w*0.09,y+h*0.16),(x+w*0.51,y+h*0.43),
         (x-w*0.53,y+h*0.7)] p

path :: [Point] -> Paint -> Double -> Sketch s ()
path ps p w = forM_ (zip ps (drop 1 ps)) $ \((x,y),(u,v)) -> line x y u v p w

-- The broad relief and the much finer broken edge are shared by the
-- stone, the undergrowth and the trees standing on that same ridge.
type Crest = Double -> Double

data Bank = Haze | Grove | Pasture | Rock

coast :: Bank -> Double -> NonEmpty Point -> Sketch s Crest
coast kind wind (first@(a,_) :| ps) = do
  key <- floor <$> range 0 100000000
  let (b,_) = foldl' (\_ next -> next) first ps
      undulation = Field.fractalNoise key (Field.Fractal 94 6 2.23 0.56)
      crown x = min sea (slope x first ps + wind * sample x * edge x)
      sample x = Field.sample undulation 0 (V3 x 0 31)
      edge x = max 0 (min 1 (min (x-a) (b-x)/27))
      ridge = [(x,crown x) | x <- [a,a+3..b]] ++ [(b,crown b)]
      top = minimum (sea : map snd ridge)
      body = case kind of
        Haze -> fade top sea 0x61888a 0x779192
        Grove -> fade top sea 0x49766e 0x204158
        Pasture -> fade top sea 0xb9b865 0x32635a
        Rock -> fade top sea 0x577178 0x163e52
  shape ((a,sea) : ridge ++ [(b,sea)]) body
  -- Keep loose brush strokes out of the water.
  clipped 0 0 1024 sea $ case kind of
    Haze -> forest Haze crown (a+7) (b-8) 13
    Grove -> do
      washes crown a b
      forest Grove crown (a+7) (b-8) 21
    Pasture -> do
      washes crown a b
      lawn crown (a+5) (b-5)
    Rock -> facets crown a b
  pure crown
  where
    slope _ (_,y) [] = y
    slope x (u,y) (next@(v,z) : more)
      | x < v = y + (z-y) * max 0 ((x-u)/(v-u))
      | otherwise = slope x next more

washes :: Crest -> Double -> Double -> Sketch s ()
washes crown a b = replicateM_ (round (b-a)) $ do
  x <- range a b
  t <- random
  let y = crown x + t * (sea-crown x)
  w <- range 3 34
  h <- range 1 12
  p <- wash <$> pick (0x112f4851 :| [0xa9a67524,0x36597152,0x2c62664a,0xf0b65a20])
  when (y > crown (x-w) && y > crown (x+w)) $ do
    tilt <- range (-0.5) 0.21
    oval x y w h p tilt

-- Jointed sea cliffs. The lower slabs lean together and catch streaks
-- of sky along their right edges. A second pass gives them ledges.
facets :: Crest -> Double -> Double -> Sketch s ()
facets crown a b = do
  lean <- range (-0.32) 0.17
  steps (a+6) (b-6) (range 10 25) $ \x -> do
    size <- range 11 44
    let w = min size (b-x+4)
        y = crown x + 2
        h = sea-y
        dx = lean*h+0.12*w
    p <- wash <$> pick (0x243e52c0 :| [0x815a5865,0x1b384dab,0x243c5273,0x9e8c7661])
    when (h>5) $ shape [(x,y),(x+0.38*w,y+2),(x+w*0.63,y+0.43*h),
                         (x+dx+w,sea),(x+dx,sea),(x-2,y+h*0.4)] p
  forM_ [0.09,0.36,0.65,0.81,0.95] $ \d ->
    steps (a+9) (b-10) (range 8 35) $ \x -> do
      size <- range 5 27
      v <- range (-0.19) 0.19
      let y = crown x + (d+v)*(sea-crown x)
          w = minimum [size, x-a, b-x]
      height <- range 6 40
      angle <- range (-0.3) 0.14
      tilt <- range (-0.2) 0.52
      let h = min height (sea-y+6)
          dx = h*lean
          depth = min 1 ((sea-crown x)/40)
      p <- wash <$> pick (0x263d50ce :| [0x394657da,0x233e53b7,0x1f3446b6,0x3b4856b2,0x35475492])
      q <- wash <$> pick (0x91908785 :| [0x807b7880,0xedac6c67,0xbc947173,0x75929970])
      when (y < sea && sea-crown x > 3) $ do
        let apex = (x+w*tilt,y-h*0.1)
            toe = (x+w,y+angle*w*depth)
        shape [(x-w*0.97,y+h*0.09),apex,toe,(x+w*0.53+dx,y+h),
               (x-w*1.1+dx,y+h*1.12),(x-w,y+h*0.62)] p
        shape [apex,toe,(x+w*0.2,y+h*0.09),(x-w*0.86,y+h*0.09)] q
        line (x+w) (y+angle*w*depth) (x+w*0.56+dx) (y+h*0.72) q 1.1
        when (w>15) $ do
          line x (y+4) (x-3+dx) (y+h) (wash 0x1c314866) 2.5
          line (x+1) (y+4) (x-1+dx) (y+h) (wash 0xc29a7840) 0.8
  replicateM_ (floor ((b-a)*1.8)) $ do
    x <- range a b
    y <- range (crown x) sea
    w <- range 0.6 8
    h <- range 2 28
    p <- wash <$> pick (0xd7986932 :| [0x8097994d,0x24354791,0x254d5d78,0x8889903b])
    when (y>crown x+4) $
      if y>sea-19 then dab x y (w*1.8) (h*0.17) p
      else shape [(x,y),(x+w*0.84,y-2),(x+w+h*lean,y+h*0.48),
                  (x+lean*h,y+h),(x-w*0.4,y+h*0.4)] p
  -- Lichen takes hold along the fissures below a damp shelf.
  forM_ [a+39,a+68..b-38] $ \x -> do
    let y = crown x
        height = min 34 ((sea-y)*0.36)
        patch = Botany.scatter (round (x+y*3)) 27 (11,height)
    when (height>9 && cos (x/37)+sin (x/15)>0) $
      forM_ patch $ \(Botany.Sprig (u,v) _ r) -> do
        let px = x+u+v*lean
            py = y+height+v
            p = if u>4 then wash 0xc3ad5a7d else wash 0x4f7a578b
        when (py>crown px) $ oval px py (r*3.6) (r*1.8) p (-0.38)

lawn :: Crest -> Double -> Double -> Sketch s ()
lawn crown a b = do
  let row = [(x,crown x) | x <- [a,a+2..b]]
  shape (row ++ [(x,y+min 20 ((sea-y)*0.4)) | (x,y) <- reverse row]) (wash 0xb4b555a1)
  steps a b (range 0.85 3) $ \x -> do
    y <- range (-0.5) 8
    w <- range 1 8
    h <- range 0.4 3.8
    p <- wash <$> pick (0xffdd7794 :| [0xb5b963d1,0xffeb978a,0x568257ac,0xd9b858bc])
    dab x (crown x+y) w h p

-- The strips break up the contact line only. The reflection belongs
-- to the water pass so that its perspective follows the train.
shore :: Double -> Double -> Sketch s ()
shore a b = do
  steps a b (range 3 12) $ \x -> do
    w <- range 4 23
    y <- range (-0.6) 2.7
    h <- range 0.4 1.6
    let p = if y>1 then wash 0x1f385952 else wash 0x183b52bd
    oval x (sea+y) w h p 0
  steps (a-4) (b+4) (range 4 19) $ \x -> do
    w <- range 2 17
    y <- range (-1) 2
    p <- wash <$> pick (0xffefb5ac :| [0xedb38c6f,0xa6cdc9a9,0x97c3c288])
    oval x (sea+y) w 0.48 p 0

-- A clump sees sky through its uppermost leaves. Keep the dabs broad
-- in the middle and thin at the light-facing edge.
canopy :: Bank -> Double -> Double -> Double -> Double -> Sketch s ()
canopy kind x y w h = do
  let sunward = cos (x/38)+sin (y/19)>0.36
      (shade,leaf,sun) = case kind of
        Haze -> (0x597c82,0x69928a,0xffdc8a46)
        Grove | sunward -> (0x2c4e50,0x6b8a56,0xffd376b8)
        Grove -> (0x224955,0x507d66,0xe5ca6d75)
        Rock | sunward -> (0x1d4049,0x426f58,0xf4c4669c)
        Rock -> (0x163e4c,0x356259,0xe1b45e81)
        Pasture -> (0x376354,0x73904e,0xffda75ac)
      body = fade (y-h) (y+h*0.63) leaf shade
  tilt <- range (-0.39) 0.09
  oval x y w h body tilt
  replicateM_ 6 $ do
    t <- range (-2.86) 2.8
    r <- range 0.25 0.57
    let dx = cos t*0.77*w
        dy = sin t*0.74*h+dx*tilt
    oval (x+dx) (y+dy) (w*r) (h*r) body tilt
    when (cos t - sin t > 0.92) $ do
      dab (x+dx+0.08*w) (y+dy-h*r*0.8) (w*r) (h*r*0.59) (wash sun)
      oval (x+dx+w*r*0.6) (y+dy-h*r*0.88) (w*r*0.36) (h*r*0.23) (wash sun) tilt
  when (w>4) $ replicateM_ 10 $ do
    u <- range (-1.04) 1.04
    v <- range (-1.03) 0.9
    r <- range 0.065 0.32
    let p | u-v>1.21 = wash sun
          | v>0.35 = ink shade
          | otherwise = ink leaf
    opacity 0.69 $ oval (x+w*u) (y+h*v+w*u*tilt) (w*r) (h*r*0.72) p tilt
  when (w>9) $ do
    let texture = Botany.scatter (round (y*7+x)) 12 (w*1.17,h*0.91)
    forM_ texture $ \(Botany.Sprig (dx,dy) spinAngle size) -> do
      let p | dy < -0.56*h && dx>0 = wash sun
            | spinAngle>pi = ink shade
            | otherwise = ink leaf
      opacity 0.7 $ oval (x+dx) (y+dy+tilt*dx) (2.4*size) (0.96*size) p (tilt+0.33*cos spinAngle)

forest :: Bank -> Crest -> Double -> Double -> Double -> Sketch s ()
forest kind crown a b height =
  steps a b (range 2.7 8) $ \x -> do
    h <- range (0.21*height) (height*(0.88+0.22*sin (x/19)))
    w <- range 0.41 1.01
    y <- range (-0.27) 0.55
    let level = crown x + h*y
    when (level < sea-3) $ canopy kind x level (w*h) (0.61*h)

-- Project every branch of a windswept tree into the plane of the
-- illustration and paint its nearer leaf clusters over the far ones.
tree :: Bank -> Double -> Double -> Double -> Double -> Sketch s ()
tree kind x y h gust = translated x y $ do
  key <- floor <$> range 0 100000000
  let habit = Botany.Habit 1.38 0.033 0.36 0.92 1.03
      site = Botany.Site h 0.9 (gust,0.35) (0.21,0.42)
      detail = if h>60 then Botany.Mid else Botany.Far
      Botany.Tree branches crowns = Botany.grow detail key habit site
      depth (Botany.Crown _ (_,_,z) _ _) = z
  forM_ branches $ \(Botany.Branch _ _ _ (a,b,c) (d,e,f) r s) -> do
    let u = 0.13*c-b
        v = 0.13*f-e
    line a u d v (ink 0x35434a) (max 0.64 (r+s))
    when (r>1) $ line (a+r*0.6) u (d+s*0.6) v (wash 0xe4ad6b95) (r*0.46)
  forM_ (sortOn depth crowns) $ \(Botany.Crown _ (a,b,c) (r,s,_) _) ->
    canopy kind a (0.13*c-b) (r*1.72) (s*0.88)

-- Stone openings are drawn from the same contour as the viaduct.
arch :: Double -> Double -> Double -> Double -> Double -> [Point]
arch x y w h rise =
  [(x+u,y-v) | (u,v) <- Masonry.outline (Masonry.segments (max w rise) 0.14)
                               (Masonry.Opening w h rise)]

-- The light is centred at (684,206) on every circuit.
lantern :: Sketch s ()
lantern = do
  _ <- coast Haze 26 ((106,sea) :| [(183,390),(265,353),(397,279),(493,304),(625,sea)])
  wood <- coast Grove 32 ((93,sea) :| [(181,374),(269,341),(356,302),(499,351),(645,sea)])
  cliff <- coast Rock 18 ((78,sea) :| [(193,428),(260,371),(380,351),(493,381),
           (603,317),(643,316),(727,314),(770,332),(792,401),(827,441),(905,sea)])
  forest Rock wood 184 430 29
  forest Grove cliff 139 606 28
  forM_ [(293,77),(381,83),(443,48),(534,52),(573,39)] $ \(x,h) -> tree Rock x (cliff x+9) h (-0.34)
  shape [(542,365),(611,309),(708,309),(762,322),(778,348),(683,333)] (ink 0x637e5b)
  tree Rock 611 324 58 (-0.76)
  tree Grove 581 333 48 (-0.72)
  tower
  house 621 317 47 21 0xad462d
  house 700 319 29 15 0xb34d2a
  box 634 303 5 7 (ink 0xffc267)
  box 710 309 4 6 (ink 0xffc267)
  wire (607,277) (658,291) 7
  post 607 320 44
  pennant 747 318 42
  clipped 0 0 1024 sea $ do
    lawn (\x -> 317+0.18*max 0 (x-710)+1.7*sin (x/6)) 568 767
    forest Rock cliff 126 584 26
    forest Rock ((+16) . cliff) 544 784 14
    let stairs = [(699,322),(753,326),(738,343),(696,350),(743,366),(777,363),
                  (751,383),(776,398),(802,398),(788,419),(813,446),(816,469)]
    translated 0 2 $ path stairs (wash 0x233949d8) 3.6
    path stairs (wash 0xd6ad7bcd) 2.17
    forM_ (zip stairs (drop 1 stairs)) $ \((x,y),(u,v)) ->
      forM_ [0.11,0.38,0.7,0.95] $ \f -> do
        let px = x+f*(u-x)
            py = y+f*(v-y)
        line (px-1.7) py (px+2.3) py (ink 0xe3c092) 1.15
        when (v-y<9) $ line px py px (py-5.4) (ink 0x34454c) 1.24
    forest Grove (\x -> 358+0.17*(735-x)) 597 706 15
    forest Rock (\x -> 395+0.1*(690-x)) 629 759 11
    forest Grove (\x -> 423+0.05*(750-x)) 751 796 9
    forM_ [(176,453,28),(317,408,21),(487,455,38),(537,435,38),(724,406,12)] $ \(x,y,h) ->
      tree Rock x y h (-0.42)
  jetty 808 858 465
  dinghy 864 sea 0xb8492b
  shore 82 899

tower :: Sketch s ()
tower = translated 684 206 $ do
  let shaft = horizontal (-19) 18 ((0,rgb 0x647885) :|
                [(0.23,rgb 0x7e9195),(0.52,rgb 0xcab9a1),(0.64,rgb 0xffe2ae),(1,rgb 0xfff7cd)])
  shape [(-19,111),(-10,14),(10,14),(19,111)] shaft
  shape [(-10,14),(11,14),(12,22),(-11,32)] (wash 0x303e5471)
  forM_ [31,58,83] $ \v -> do
    shape (arch 3 v 2.1 6.4 1.7) (ink 0x284453)
    line 0.6 v 6.1 v (ink 0xa88a6d) 1.1
  forM_ [23,35..105] $ \v -> do
    line (-7) v 7 (v+0.25) (wash 0xffefb568) 0.65
    line (-10) (v+0.8) 1 (v+1.3) (wash 0x4263733c) 0.72
  box (-20) 105 40 7 (ink 0x657375)
  shape [(-16,10),(16,10),(13,15),(-13,15)] (ink 0x354552)
  box (-17) 9 34 3 (ink 0x2c3c47)
  box (-10) (-10) 20 19 (ink 0x324853)
  box (-7) (-8) 14 15 (ink 0xffae4e)
  box (-3) (-7) 6 13 (ink 0xfff9c1)
  shape [(-14,-10),(-8,-16),(0,-21),(9,-16),(14,-10)] (ink 0xb5492f)
  shape [(-14,-10),(-8,-16),(0,-21),(-3,-10)] (ink 0x563c42)
  box (-13) (-11) 26 2 (ink 0x2c404c)
  line 0 (-19) 0 (-34) (ink 0x273d46) 1.5
  roundel 0 (-23) 2.7 (ink 0x47505a)
  forM_ [-16,-8,0,8,16] $ \x -> line x 0 x 11 (ink 0x2d4250) 1
  box (-17) 0 34 1.3 (ink 0x2a4250)
  glow 0 0 29 0xffb74c66
  glow 0 0 11 0xffd88ac2
  roundel 0 0 2.2 (ink 0xfffed7)

-- In the inhabited bays the sun reaches gable ends, wires and the top
-- course of the sea wall first. Most of the windows stay cool.
house :: Double -> Double -> Double -> Double -> Word32 -> Sketch s ()
house x y w h tile = translated x y $ do
  overhang <- range 0.21 0.42
  let g = min (w*overhang) (h*0.8)
      e = w-g
      r = min (h*0.7) (g*0.82)
      a = e+g*0.45
      k = negate h
  shade <- pick (0x5f7478 :| [0x748487,0x9f8d7a,0x537483,0xa18972])
  box 0 k w h (fade k 0 shade 0x526268)
  shape [(e,0),(e,k),(a,k-r),(w,k),(w,0)] (fade (k-r) 1 0xffefc5 0xe5b987)
  box 0 k e (h*0.26) (wash 0x233d5365)
  forM_ [2.5,5.5..e-1] $ \u -> line u (k+3) u (-1) (wash 0x243c521c) 0.92
  let level z offset = do
        let wy = z + h*0.21
        steps (w*0.1) (e-3) (pure (max 5 (w*0.17))) $ \u -> do
          lit <- (<0.39) <$> random
          let p = if lit then ink 0xffc267 else ink 0x29424f
              ww = max 3.4 (w*0.112)
          box (u-0.54) (wy-0.7) (ww+1.05) (offset+1.1) (ink 0x495057)
          box u wy ww offset p
          line u (wy+offset) (u+ww+0.4) (wy+offset) (wash 0xffdc9399) 0.65
          when (ww>5 && not lit) $ line (u+ww/2) wy (u+ww/2) (wy+offset) (ink shade) 0.7
  level k (min (h*0.39) 7)
  when (h>22) $ level (k*0.52) (h*0.26)
  box (a-g*0.17) (k*0.66) (g*0.33) (h*0.6) (ink 0x3c4c53)
  line (a-g*0.2) (k*0.66) (a+g*0.28) (k*0.66) (ink 0x957865) 1
  when (w>34) $ do
    box (w*0.3) (k-r-5) 3.8 11 (ink 0x5e5d5d)
    box (w*0.3-1) (k-r-6) 5.7 2 (ink 0x344953)
  shape [(-3,k+0.6),(g*0.5,k-r),(a,k-r),(e+1,k+0.4)]
    (fade (k-r) (k+2) tile 0x693e42)
  steps 0 (e-0.6) (pure 3.7) $ \u ->
    line (u+g*0.5) (k-r) u k (wash 0xffda8e45) 0.87
  forM_ [0.29,0.62,0.83] $ \v ->
    line (v*g*0.5) (k-v*r) (e+v*g*0.5) (k-v*r) (wash 0x49393c4b) 0.83
  path [(-3,k+0.7),(e,k+0.7),(a,k-r),(w+2,k+0.4)] (ink 0x42393b) 1.4
  line (g*0.5) (k-r) (a+1) (k-r) (ink 0xf5ad78) 1.36
  line a (k-r) (w+1) (k-0.8) (ink tile) 1.8
  box (-1) (-2) (w+1) 2 (wash 0x364c54ad)

village :: Double -> Double -> Crest -> Double -> Sketch s ()
village a b ground size =
  steps a b (range (19*size) (37*size)) $ \x -> do
    w <- range (18*size) (44*size)
    h <- range (13*size) (25*size)
    tile <- pick (0xa95239 :| [0xbd5a39,0x587580,0xa86049,0xd7703e,0x38576b,0x995044])
    let y = ground (x+w*0.5)
    house x y w h tile
    p <- random
    when (p>0.4) $ tree Rock x (y+1) (h*1.57) (-0.29)

wire :: Point -> Point -> Double -> Sketch s ()
wire (x,y) (u,v) sag =
  path [(x+(u-x)*f, y+(v-y)*f+4*sag*f*(1-f)) | f <- [0,0.0625..1]]
       (wash 0x213643d9) 0.86

post :: Double -> Double -> Double -> Sketch s ()
post x y h = do
  line x y (x-0.5) (y-h-3) (ink 0x484950) 1.85
  box (x-5.2) (y-h+2) 10 1.1 (ink 0x4a464c)
  forM_ [-4.4,3.2] $ \d -> box (x+d) (y-h+0.5) 1.1 1.6 (ink 0x344454)

pennant :: Double -> Double -> Double -> Sketch s ()
pennant x y h = translated x (y-h) $ do
  line 0 (-2) 0 h (ink 0x46434b) 1.4
  shape [(0,0),(-8,-1),(-15,1),(-22,0),(-14,6),(-9,5),(0,8)] (ink 0xc54d2c)
  shape [(-7,0),(-14,1),(-15,6),(-10,5)] (wash 0x743949af)
  line 0 0 (-7) (-1) (ink 0xffb05e) 1.3

quay :: Double -> Double -> Double -> Sketch s ()
quay a b y = do
  box a y (b-a) (sea-y) (fade y sea 0x63757a 0x203c51)
  steps a b (range 9 24) $ \x -> do
    w <- range 3 16
    h <- range 0.26 1
    p <- wash <$> pick (0x28374a6d :| [0x4761678d,0xd6a87a5a,0x829396a5])
    box x y w ((sea-y)*h) p
    line x y x sea (wash 0x1a364b9b) 0.88
  box a y (b-a) 2 (ink 0xba9a7d)
  box a y (b-a) 0.83 (ink 0xffda91)
  forM_ [a+5,a+11..b-4] $ \x -> do
    let bottom = y+4+(sea-y-4)*(0.5+0.45*sin (x*0.62))
    line x (y+2) x bottom (wash 0x1b304857) (1+0.8*sin (x/4))
    line (x+0.67) (y+2) (x+0.67) bottom (wash 0xa1978554) 0.76
  forM_ [a+17,a+62..b-12] $ \x -> do
    line x y (x-2) (y+6) (ink 0x273643) 1.6
    roundel (x-3) (y+8) 4.26 (ink 0x203441)
    roundel (x-3) (y+8) 2.12 (ink 0x5b7175)
  steps (a+6) b (range 26 52) $ \x -> box x (y-3) 4 6 (ink 0x193847)

jetty :: Double -> Double -> Double -> Sketch s ()
jetty a b y = do
  forM_ [a+3,a+18..b] $ \x -> do
    line x (y-2) (x+0.5) sea (ink 0x273b48) 2.7
    when (x+14<b) $ line x (sea-2) (x+14) y (ink 0x33434b) 1.5
  box a y (b-a) 4 (ink 0x253945)
  box a y (b-a) 1.4 (ink 0xb08762)
  box a y (b-a) 0.62 (ink 0xffc783)

dinghy :: Double -> Double -> Word32 -> Sketch s ()
dinghy x y hull = translated x y $ do
  shape [(-24,-10),(-10,-7),(14,-7),(24,-9),(17,0),(-17,0)] (ink hull)
  shape [(-20,-7),(-10,-5),(14,-5),(21,-6),(17,0),(-17,0)] (ink 0x273f51)
  path [(-24,-10),(-10,-7),(14,-7),(24,-9)] (ink 0xffcd84) 1
  let shift = 5*sin (x*0.92)
      top = -32+7*cos (x/13)
  translated shift 0 $ do
    box (-8) (-14) 14 7 (ink 0xffdfa0)
    box (-7) (-13) 8 3.7 (ink 0x455a64)
    box (-10) (-15) 18 1.6 (ink hull)
    line (-5) (-14) (-5) top (ink 0x253e4d) 1.3
    line (-5) (top+4) (19-shift) (-7) (ink 0x3c5159) 0.82
    box (-10) top 5 3.6 (ink 0xb64734)

fishing :: Sketch s ()
fishing = do
  _ <- coast Haze 37 ((91,sea) :| [(224,397),(373,357),(491,396),(634,345),(739,342),(880,sea)])
  hill <- coast Grove 26 ((132,sea) :| [(247,441),(372,391),(493,383),(605,345),
               (663,331),(741,368),(815,439),(909,sea)])
  forM_ [(521,41),(579,56),(697,38),(725,53),(756,64)] $ \(x,h) ->
    tree Grove x (hill x+5) h (-0.2)
  village 420 667 ((+36) . hill) 0.7
  forest Grove (\x -> 396+13*sin (x/39)) 377 732 25
  village 324 719 (\x -> 414+13*sin (x/54)) 0.95
  _ <- coast Rock 12 ((112,sea) :| [(214,441),(331,426),(409,430),(540,406),
              (610,412),(769,415),(868,433),(903,459),(944,sea)])
  forest Grove (\x -> 430+4*sin (x/19)) 218 833 15
  village 245 671 (\x -> 449+3*sin (x/27)) 1.16
  tree Grove 700 453 78 (-0.1)
  house 683 454 60 27 0xb34c29
  house 751 453 43 30 0x7c5750
  forest Rock (\x -> 459-16*sin (x/32)) 810 892 20
  let cables = [(257,406),(373,396),(501,405),(612,400),(749,393),(831,412)]
  forM_ cables $ \(x,y) -> post x 456 (456-y)
  forM_ (zip cables (drop 1 cables)) $ \(u,v) -> wire u v 10
  quay 209 860 451
  jetty 85 278 462
  pennant 134 462 48
  -- Clothes drying between two poles over the boat sheds.
  wire (372,407) (438,413) 8
  line 438 413 438 437 (ink 0x3c4651) 1.36
  forM_ [(382,412,0xffe6af),(393,416,0xb75533),(404,418,0x9bbcc0),(416,418,0xffebb7)] $ \(x,y,p) ->
    shape [(x,y),(x+7,y),(x+5,y+9),(x-2,y+8)] (ink p)
  forM_ [(173,0xbb4330),(284,0x508a8d),(332,0xbe6a44),(603,0xb3392e),
         (741,0x407489),(803,0xc9502e)] $ \(x,c) -> dinghy x sea c
  shore 112 937

-- A long upper arch around a smaller, displaced one leaves a sliver
-- of the cool underside visible on the far side of each opening.
viaduct :: Double -> Double -> Int -> Double -> Double -> Sketch s ()
viaduct left deck count spanWidth rise = do
  let width = fromIntegral count*spanWidth
      h = sea-deck-rise-21
      r = spanWidth*0.413
  forM_ [0..count-1] $ \i -> translated (left+(fromIntegral i+0.5)*spanWidth) sea $ do
    let masonry offset depth p =
          let outline = arch offset 0 depth h rise
              edge = spanWidth/2+0.3
          in shape ([(-edge,0),(-edge,deck-sea),(edge,deck-sea),(edge,0)] ++ reverse outline) p
        outer = arch 0 0 (r+5) h (rise+5)
        inner = arch 0 0 r h rise
    masonry (-7) (r-3) (ink 0x243e50)
    masonry 0 r (fade (deck-sea) 0 0xac9580 0x365367)
    forM_ (Botany.scatter i 126 (spanWidth*0.66,sea-deck)) $ \(Botany.Sprig (u,v) _ size) -> do
      let x = max (-spanWidth/2+4) (min (spanWidth/2-4) u)
          y = deck-sea+abs v
          height = -h - rise*sqrt (max 0 (1-(x/r)^(2::Int)))
      when (y < height-3 || abs x>r+4) $ do
        let p = if size>1 then wash 0xe9c98c32 else wash 0x33455245
        line (x-2.5*size) y (x+3*size) y p (size*3.34)
    shape (outer ++ reverse inner) (ink 0xd5b28d)
    path outer (ink 0x634f52) 1.4
    forM_ (zip outer inner) $ \((ax,ay),(bx,by)) ->
      line ax ay bx by (wash 0x714e4670) 0.84
    let key = -h-rise
    shape [(-4.6,key-7),(4.6,key-7),(3.6,key+2),(-3.3,key+2)] (ink 0xe9c18e)
    line (-4.6) (key-7) (-3.3) (key+2) (ink 0x70504b) 0.93
    box (r+5) (-h-2) (spanWidth-2*r-10) (h+2) (wash 0x3443514b)
    box (r+5) (-h-3) (spanWidth-2*r-8) 4 (ink 0x8a7066)
    line (r+4) (-h-3) (spanWidth-r-2) (-h-3) (ink 0xffce8d) 1.4
    forM_ [-h+4,-h+12..(-9)] $ \y -> do
      line (r+0.6) y (0.5*spanWidth) y (wash 0x223a5267) 0.76
      line (-0.5*spanWidth) y (-r-0.6) y (wash 0x223a5267) 0.76
    forM_ [deck-sea+8,deck-sea+16..(-h)] $ \y -> do
      let extent = sqrt (max 0 (1-((y+h)/rise)^ (2::Int)))*(r+5)
      forM_ [-1,1] $ \side -> line (side*spanWidth/2) y (side*extent) y (wash 0x423c4439) 0.73
  box left deck width 7 (ink 0x374956)
  box left (deck+7) width 3 (wash 0x2e405374)
  box left deck width 1.5 (ink 0xffce8a)
  forM_ [1..count-1] $ \i -> do
    let centre = left+spanWidth*fromIntegral i
    box (centre-12) (sea-11) 25 11 (ink 0x354551)
    line (centre-13) (sea-11) (centre+13) (sea-11) (ink 0xa38b74) 1
    line centre (sea-h-2) centre (sea-11) (wash 0xefd09463) 2.1
    forM_ (Botany.scatter (19*i) (5+3*i) (9,4)) $ \(Botany.Sprig (u,v) _ size) ->
      oval (centre+u-3) (sea-h-2+v) (2.8*size) (1.2*size) (ink 0x536657) (-0.24)
  forM_ [left,left+9..left+width] $ \x -> line x deck x (deck-7) (ink 0x394553) 0.86
  line left (deck-7) (left+width) (deck-7) (ink 0x334454) 1.2

-- | Independent 288 by 80 plate. The three coaches extend from x=20
-- to x=263, the wheels touch y=60 and the contact shoe is at (127,12).
-- Translate by (left end - 20, 277) over the viaduct in plate 2.
train :: Sketch s ()
train = translated 20 60 $ do
  path [(105,-31),(92,-38),(107,-48),(118,-38),(105,-31)] (ink 0x34434d) 1.66
  line 95 (-48) 119 (-48) (ink 0x3d4853) 1.8
  line 96 (-47) 119 (-47) (ink 0xaa7a58) 0.61
  box 72 (-11) 109 3 (ink 0x2b414c)
  forM_ [0,82,164] $ \x -> translated x 0 $ do
    forM_ [9,18,59,68] $ \u -> do
      roundel u (-4) 4 (ink 0x233946)
      roundel u (-4) 1.45 (ink 0x657379)
    box 4 (-8) 73 6 (ink 0x273947)
    box 0 (-30) 79 24 (fade (-29) (-6) 0xda5632 0x9a3226)
    box 0 (-30) 79 3 (fade (-30) (-27) 0x576471 0xf4d09f)
    box 0 (-27.4) 79 1 (ink 0xe5d2ad)
    box 0 (-15) 79 3 (ink 0xffc67c)
    box 0 (-7.5) 79 1.36 (ink 0x753b37)
    box 9 (-33) 27 3 (ink 0x596370)
    box 46 (-33) 21 3 (ink 0x61626a)
    forM_ [3,12.76..72] $ \u -> do
      box u (-25) 6.7 8 (ink 0x2d4851)
      if cos (x+u*1.09+0.5)>0.34
        then box (u+0.6) (-24.4) 5.7 6.7 (ink 0xffc267)
        else box u (-24) 4.3 2.7 (ink 0x8cb5b7)
      line u (-17) (u+6.7) (-17) (ink 0xffbe72) 0.83
    forM_ [1,69] $ \u -> do
      box u (-27) 0.85 19 (ink 0x6c3e3c)
      box (u+8) (-27) 0.85 19 (ink 0x6c3e3c)
  roundel 1.65 (-10.5) 1.5 (ink 0xffdea7)
  roundel 241.4 (-10.5) 1.5 (ink 0xffcf82)

crossing :: Sketch s ()
crossing = do
  _ <- coast Haze 28 ((80,sea) :| [(185,348),(321,386),(443,sea)])
  _ <- coast Haze 14 ((621,sea) :| [(733,410),(811,364),(910,sea)])
  viaduct 240 337 5 107 66
  line 291 289 796 289 (ink 0x3f4c54) 0.74
  forM_ [300,424,548,672,796] $ \x -> do
    post x 336 53
    when (x<796) $ wire (x,283) (x+124,283) 6
  _ <- random  -- Preserve the planting of the original still cels.
  a <- coast Rock 25 ((67,sea) :| [(117,407),(177,335),(232,329),(292,337),(302,405),(321,440),(366,sea)])
  b <- coast Rock 23 ((697,sea) :| [(732,434),(753,341),(793,335),(846,312),(866,330),(906,398),(939,sea)])
  forest Rock a 103 278 25
  forest Grove b 783 919 32
  forM_ [(161,64),(190,105),(240,49)] $ \(x,h) -> tree Grove x (a x+16) h (-0.46)
  forM_ [(789,42),(839,70),(878,51)] $ \(x,h) -> tree Rock x (b x+19) h (-0.32)
  shore 72 370
  shore 702 938
  forM_ [347,454,561,668] $ \x -> shore (x-8) (x+9)

-- The farm slopes are divided along their contours. Each terrace
-- sags between stone walls and ends in a scattering of harvested rows.
fields :: Crest -> Double -> Double -> Sketch s ()
fields hill a b = clipped 0 0 1024 sea $
  forM_ [0.08,0.23,0.35,0.53,0.69,0.84] $ \f -> do
    phase <- range 0 (2*pi)
    let row x = hill x + (sea-hill x)*(f+0.041*sin (x/44+phase))
    steps a (b-12) (range 62 145) $ \x -> do
      w <- range 74 159
      let end = min (x+w) b
          edge = [(u,row u) | u <- [x,x+4..end]]
      h <- range 6 19
      p <- pick (0xb7aa55 :| [0x819854,0x97a354,0x698954,0xd0b95d])
      shape (edge ++ [(u+4,v+h) | (u,v) <- reverse edge])
            (fade (row x) (row x+h) p 0x476757)
      path edge (wash 0xffdb7b85) 1.45
      path [(u+4,v+h) | (u,v) <- edge] (wash 0x2b514ba3) 1.9
      steps x end (range 3 9) $ \u -> do
        let v = row u
        line u v (u-7) (v+h*0.7) (wash 0xeac76772) 1.47
        z <- range (-2) 1
        dab u (v+z) 3.1 1.8 (wash 0xffe28093)

windmill :: Double -> Double -> Double -> Double -> Sketch s ()
windmill x y h angle = translated x y $ do
  let a = h*0.25
      b = h*0.147
      k = h*0.88
  shape [(-a,1),(-b,-k),(b,-k),(a,1)]
    (horizontal (-a) a ((0,rgb 0x687880) :| [(0.38,rgb 0xb9afa0),(0.7,rgb 0xffdeaa),(1,rgb 0xffeec3)]))
  shape [(-a*0.94,-k),(0,-h*1.22),(a*0.94,-k)]
      (horizontal (-a) a ((0,rgb 0x613d42):|[(0.67,rgb 0xb9502c),(1,rgb 0xee8b43)]))
  line (-a) (-k) a (-k) (ink 0x543b3b) 2.6
  shape (arch (h*0.06) 0 (h*0.046) (h*0.16) (h*0.045)) (ink 0x314352)
  box (h*0.023) (-h*0.55) (h*0.068) (h*0.1) (ink 0x46505c)
  box (h*0.034) (-h*0.537) (h*0.052) (h*0.076) (ink 0xffc267)
  forM_ [-0.2,-0.1..0.24] $ \u ->
    line (u*h) (-h*0.29) (u*h) (-h*0.39) (ink 0x5c4740) 1
  box (-a-1) (-h*0.31) (2*a+2) 2.2 (ink 0x574046)
  line (-a) (-h*0.39) a (-h*0.39) (ink 0x714f41) 1
  line (-a) (-h*0.39-1) a (-h*0.39-1) (ink 0xffc376) 0.82
  forM_ [0,pi/2,pi,pi*1.5] $ \theta -> do
    let c = cos (angle+theta)
        s = sin (angle+theta)
        pt u v = ((u*c-v*s)*h,(u*s+v*c)*h-k)
        beam u v f g p w = path [pt u v, pt f g] p w
    shape [pt 0.22 0,pt 0.97 0,pt 0.97 0.18,pt 0.25 0.088] (ink 0xffe7b6)
    beam 0.26 0.094 0.97 0.18 (ink 0x9b7060) (h*0.014)
    forM_ [0.26,0.35..1] $ \u -> beam u 0 u (0.054+u*0.14) (ink 0x9f725c) (h*0.012)
    beam 0 0 1.02 0 (ink 0x523e40) (h*0.032)
  roundel 0 (-k) (0.073*h) (ink 0x7f4935)
  roundel 1 (-k-1) (0.031*h) (ink 0xffbe6d)

mills :: Sketch s ()
mills = do
  _ <- coast Haze 34 ((173,sea) :| [(311,389),(448,318),(542,322),(632,383),(777,sea)])
  hill <- coast Pasture 13 ((67,sea) :| [(166,402),(217,374),(314,333),(380,327),
           (456,364),(547,374),(648,396),(740,385),(825,413),(944,sea)])
  fields hill 104 911
  phase <- range 0.37 0.91
  windmill 548 (hill 548+2) 49 (phase+0.26)
  windmill 327 (hill 327+4) 79 phase
  tree Grove 255 (hill 255+3) 43 (-0.5)
  tree Grove 267 (hill 267+10) 57 (-0.33)
  house 373 (hill 409+3) 51 25 0xbc5430
  let fence x = hill x+18
  forM_ [211,224..402] $ \x -> line x (fence x-8) x (fence x+1) (ink 0x645640) 1.7
  path [(x,fence x-6) | x <- [211,214..402]] (ink 0xedcd8d) 1.6
  forest Grove ((+11) . hill) 406 480 12
  _ <- coast Grove 14 ((189,sea) :| [(292,450),(394,431),(457,423),(553,433),
              (670,449),(768,436),(866,436),(942,sea)])
  village 636 785 (\x -> 451+4*sin (x/22)) 0.96
  forM_ [(131,461,39),(153,453,50),(572,451,68),(603,458,54),(825,451,71)] $ \(x,y,h) ->
    tree Rock x y h (-0.49)
  foot <- coast Rock 8 ((61,sea) :| [(133,449),(217,460),(325,447),(415,455),
             (530,459),(633,450),(776,456),(833,441),(927,458),(966,sea)])
  forest Rock foot 103 905 9
  shore 65 965

-- Pale sea stacks: fine, nearly horizontal layers are washed out
-- between tougher shelves. Each has its own strand and wind exposure.
stack :: Double -> Double -> Double -> Double -> Sketch s ()
stack x w h reach = translated x sea $ do
  e <- range (-0.22) 0.17
  let edge s t = w*(0.45+0.19*t+0.14*cos (t*7.6+0.8*sin (x*0.54))
                         +0.061*sin (t*14.4+s+x)+0.039*sin (t*27+x*s))
      centre t = w*e*t
      curve t =
        let l = centre t-edge (-1) t
            b = centre t+edge 1 t
        in [(l+u*(b-l),-h*t-0.07*h*sin (6*t)*u-0.012*h*sin (t*9+u*17))
           | u <- [0,0.1..1]]
      strata t z = curve t ++ reverse (curve z)
      layers = [0,0.106,0.29,0.34,0.47,0.51,0.66,0.78,0.89,1.04]
  forM_ (zip layers (drop 1 layers)) $ \(t,z) -> do
    p <- pick (0xb9a58a :| [0xd1b393,0xbba58a,0x9a9280])
    let ochre = horizontal (-w*0.57) (w*0.54) ((0,rgb 0x384d5a) :|
                    [(0.45,rgb 0x626c72),(0.81,rgb p),(1,rgb 0xefce9d)])
    shape (strata t z) ochre
    path (curve t) (wash 0x263d518f) 2.1
    forM_ [1..14::Int] $ \_ -> do
      u <- range (-0.87) 0.92
      y <- range t z
      let px = centre y+u*edge (signum u) y
      q <- wash <$> pick (0x6146474a :| [0xffdf914a,0x28394a83,0x574c5145])
      dab px (-h*y) (w*0.097) (h*0.037) q
      line px (-h*y) (px-2) (-h*t) q (w*0.029)
  forM_ [-0.36,-0.23,0.28,0.46] $ \u -> do
    let cut = [(centre t+w*u+3*cos (t*25+u*x),-h*t) | t <- [0.57,0.63..1]]
    path cut (wash 0x334458b1) 1.42
  let top = centre 1
  tree Rock (top+0.24*w) (-h+3) reach (-0.72)
  when (w>67) $ tree Grove (top-0.23*w) (-h+5) (reach*0.62) (-0.65)
  forest Rock (\u -> -h+3*cos (u/w*5)) (top-0.64*w) (top+0.57*w) (min 28 (h*0.55))
  forM_ [-0.43,-0.28..0.45] $ \u -> do
    r <- range 0.04 0.19
    canopy Grove (u*w+top) (-h+3) (r*w) (r*h)
  shape [(-w*0.79,-5),(-w*0.53,-0.12*h),(w*0.57,-4),(w*0.77,0),(-w*0.72,0)] (ink 0x334b5a)
  forM_ (Botany.scatter (round x) 42 (0.73*w,3)) $ \(Botany.Sprig (u,v) _ size) ->
    oval u (v-3) (size*7) (size*2.7) (wash 0x364755eb) (-0.17)
  translated (-x) (-sea) $ shore (x-0.66*w) (x+0.61*w)

needles :: Sketch s ()
needles = do
  stack 240 56 23 43
  stack 422 147 74 110
  stack 520 81 34 72
  stack 712 113 97 72
  stack 797 41 17 26

-- Separate ribs on a copper dome turn from sea blue into reflected
-- sunlight. The shutter is open, with its telescope looking south.
dome :: Double -> Double -> Double -> Sketch s ()
dome x y r = translated x y $ do
  let arc z = [(z*r*cos f,-r*sin f) | f <- [0,0.098175..pi+0.02]]
      base = r*0.56
  box (-r) 0 (2*r) base (horizontal (-r) r ((0,rgb 0x7a898e) :|
                 [(0.5,rgb 0xe8cfad),(1,rgb 0xffecbe)]))
  forM_ [-0.84,-0.56..0.93] $ \u -> box (r*u) (r*0.19) (r*0.11) (r*0.2) (ink 0x354c5e)
  forM_ [-0.56,0.28] $ \u -> box (r*u) (r*0.21) (r*0.105) (r*0.18) (ink 0xffc267)
  shape (arch 0 0 r 0 r)
    (horizontal (-r) r ((0,rgb 0x34556c) :| [(0.49,rgb 0x57918f),(0.8,rgb 0x9ec0aa),(1,rgb 0xfed598)]))
  forM_ [0.25,0.58,0.83,1] $ \a -> path (arc a) (wash 0xffda8a79) (r*0.024)
  box (-r*1.08) (-r*0.03) (r*2.16) (r*0.14) (ink 0x374e5c)
  box (-r*1.08) (-r*0.03) (r*2.16) (r*0.028) (ink 0xeec481)
  shape [(r*0.18,0),(r*0.15,-0.38*r),(0,-r),(-r*0.1,-r),
         (0.23*r,-r),(r*0.38,-r*0.52),(r*0.41,0)] (ink 0x253e52)
  when (r>32) $ do
    box (-r*1.07) (r*0.5) (2.14*r) 3.5 (ink 0x3c4853)
    forM_ [-r,-r+7..r] $ \u ->
      line u (r*0.51) u (r*0.39) (ink 0x46515b) 1
    line (-r-2) (r*0.39) (r+2) (r*0.39) (ink 0x495464) 1.2
    line (r*0.24) (-0.54*r) (r*0.99) (-1.16*r) (ink 0x394b55) (r*0.14)
    line (r*0.19) (-0.55*r) (r*0.96) (-1.19*r) (ink 0xb8c3b0) (r*0.075)
    line (r*0.93) (-1.25*r) (r*1.06) (-1.1*r) (ink 0x2c4550) (r*0.08)

observatory :: Sketch s ()
observatory = do
  _ <- coast Haze 34 ((153,sea) :| [(277,358),(405,314),(521,329),(753,440),(785,sea)])
  ridge <- coast Grove 31 ((118,sea) :| [(190,424),(346,341),(447,321),(510,248),
            (551,233),(643,244),(683,302),(794,386),(861,422),(891,sea)])
  shape [(424,341),(480,270),(516,230),(638,230),(683,319),(559,347)]
    (fade 232 340 0x977f65 0x415860)
  house 518 240 89 28 0x4d6c7a
  dome 590 206 51
  dome 497 246 25
  line 531 220 531 147 (ink 0x405264) 2
  wire (510,227) (531,155) 1.7
  wire (531,155) (546,219) 1.4
  forM_ [160,169,178] $ \v -> line 524 v 538 v (ink 0x4a5d64) 1.5
  roundel 531 148 2.15 (ink 0xf18c4b)
  forest Rock (\x -> 254+0.004*(x-580)*(x-580)) 477 686 21
  forM_ [(388,67),(418,59),(471,54),(636,36),(692,47),(707,71)] $ \(x,h) ->
    tree Grove x (ridge x+16) h (-0.24)
  mid <- coast Grove 32 ((160,sea) :| [(232,421),(297,396),(429,329),(536,307),(637,265),
            (685,296),(766,352),(839,421),(896,sea)])
  forest Rock ((+27) . mid) 243 816 42
  cliff <- coast Rock 25 ((118,sea) :| [(243,435),(367,427),(444,406),(538,365),
            (598,371),(662,337),(765,411),(841,420),(905,sea)])
  forest Grove cliff 196 873 31
  forest Rock ((+16) . cliff) 439 679 31
  forM_ [309,412,567,595,711,745] $ \x -> tree Rock x (cliff x) 53 (-0.4)
  house 290 449 51 26 0xa34a2e
  forest Rock (\x -> 452+2*sin (x/25)) 272 368 7
  shore 125 903

-- The long, straight cedars behind the sanctuary are sheltered from
-- the salt wind. Foliage breaks into sweeping fans near their feet.
cedar :: Double -> Double -> Double -> Sketch s ()
cedar x y h = translated x y $ do
  slant <- range (-0.062) 0.04
  width <- range 0.083 0.153
  let w = h*width
  shape [(-0.021*h,0),(h*slant,-h*1.01),(0.021*h,0)] (ink 0x33414a)
  shape [(0,-0.075*h),(-w,-0.36*h),(h*slant,-h),(w,-0.31*h)]
        (fade (-h) 0 0x466c5d 0x153f4d)
  steps 0.18 1 (range 0.037 0.087) $ \t -> do
    let px = slant*t*h
        py = -h*t
    forM_ [-1,1] $ \side -> do
      size <- range 0.67 1.46
      let r = w*(1-t*0.97)*size*side
          v = min (h*0.11) (h*(1-t))
          p = if side==1 then 0x557452 else 0x265456
      shape [(px-0.21*r,py-v),(px+r*0.66,py),(px+1.31*r,py+0.055*h),
             (px+0.79*r,py+h*0.049),(px+r,py+0.084*h),(px-0.3*r,py+0.062*h)]
            (fade (py-v) (py+0.08*h) p 0x173e48)
      when (side==1) $
        line (px+r*0.59) (py-0.015*h) (px+r*1.31) (py+0.055*h) (wash 0xe1b8607f) (max 0.78 (h*0.009))

torii :: Double -> Double -> Double -> Sketch s ()
torii x y h = translated x y $ do
  forM_ [-1,1] $ \s -> do
    let col = 0.34*s*h
    line col 0 (col*0.91) (-0.87*h) (ink 0x88342a) (h*0.092)
    line (col+h*0.021) 0 (col*0.91+h*0.021) (-0.87*h) (ink 0xe95c2e) (h*0.047)
    box (col-0.072*h) (-h*0.139) (0.144*h) (h*0.139) (ink 0x243341)
    box (col-0.08*h) (-h*0.14) (0.16*h) (h*0.03) (ink 0x795044)
  box (-0.48*h) (-0.71*h) (0.96*h) (0.065*h) (ink 0xce4928)
  box (-0.48*h) (-0.71*h) (0.96*h) (0.012*h) (ink 0xffb465)
  box (-0.5*h) (-0.9*h) h (0.084*h) (ink 0xc84727)
  shape [(-0.6*h,-h),(-0.39*h,-0.949*h),(0.4*h,-0.949*h),
         (0.6*h,-h),(0.55*h,-0.88*h),(-0.55*h,-0.88*h)] (ink 0x293d48)
  box (-0.061*h) (-0.85*h) (0.122*h) (0.17*h) (ink 0x714032)
  box (-0.043*h) (-0.84*h) (0.084*h) (0.139*h) (ink 0x273e4b)
  path [(-0.6*h,-h),(-0.39*h,-0.949*h),(0.4*h,-0.949*h),
        (0.6*h,-h)] (ink 0x987d66) 1.3
  wire (-0.31*h,-0.65*h) (0.31*h,-0.65*h) (0.09*h)
  forM_ [-0.19,-0.095..0.21] $ \u ->
    line (u*h) ((-0.56-u*u)*h) ((u-0.02)*h) ((-0.493-u*u)*h) (ink 0xffecb5) (0.022*h)

sanctuary :: Sketch s ()
sanctuary = do
  _ <- coast Haze 32 ((95,sea) :| [(174,402),(327,366),(413,336),(545,385),(633,sea)])
  hill <- coast Grove 23 ((114,sea) :| [(243,422),(330,353),(418,323),(545,350),(648,410),(707,sea)])
  steps 191 641 (range 8 23) $ \x -> do
    h <- range 51 (89+54*max 0 (sin (x/59)))
    cedar x (hill x+16) h
  let eaves x y w = translated x y $ do
        shape [(-w*0.59,-5),(-w*0.4,-9),(-w*0.29,-24),(w*0.29,-24),
               (w*0.42,-9),(w*0.59,-5),(w*0.46,0),(-w*0.46,0)] (fade (-25) 0 0x617579 0x263e4b)
        forM_ [-0.28,-0.25..0.29] $ \u ->
          line (w*u) (-23) (w*u*1.37) (-2) (wash 0xa2a48c72) 0.97
        line (-w*0.33) (-25) (w*0.33) (-25) (ink 0x37404a) 3
        forM_ [-0.24,-0.08,0.08,0.24] $ \u ->
          line (u*w) (-29) (u*w+2) (-24) (ink 0x735648) 4
        forM_ [-1,1] $ \side -> do
          line (side*w*0.24) (-22) (side*w*0.37) (-38) (ink 0x614641) 3.5
          line (side*w*0.24) (-24) (side*w*0.37) (-39) (ink 0xefa853) 1
        path [(-w*0.59,-5),(-w*0.38,0),(w*0.39,0),(w*0.59,-5)] (ink 0xffb95e) 1.1
  forM_ [(364,356,87),(528,357,91),(444,345,114)] $ \(x,y,w) -> do
    box x y w 41 (ink 0x713a33)
    box (x+3) (y+10) (w-6) 26 (ink 0x233946)
    forM_ [x+6,x+9..x+w-3] $ \u ->
      line u (y+11) u (y+33) (ink 0x825541) 1.5
    forM_ [x+8,x+w-13] $ \u ->
      box u (y+12) 6 13 (ink 0xffc267)
    forM_ [x,x+12..x+w] $ \u -> do
      box u (y+1) 5 38 (ink 0xc14825)
      box (u+3) (y+1) 1.5 38 (ink 0xdf833e)
    box (x-4) (y+35) (w+8) 5 (ink 0x9e4228)
    box (x-5) (y+34) (w+10) 1.6 (ink 0xffb164)
    box (x-4) (y+27) (w+8) 2 (ink 0xe17743)
    eaves (x+w*0.5) (y+5) (w+21)
  cliff <- coast Rock 18 ((113,sea) :| [(201,427),(263,416),(341,377),(392,369),
              (460,391),(518,390),(635,404),(676,443),(764,sea)])
  forest Rock cliff 148 442 31
  forest Grove cliff 561 696 26
  forM_ [(275,88),(332,101),(591,69),(614,98),(651,109)] $ \(x,h) ->
    tree Rock x (cliff x+5) h (-0.33)
  shape [(480,388),(521,388),(569,sea),(431,sea)] (ink 0x655952)
  forM_ [0,0.05..1] $ \t -> do
    let w = 21+43*t
    line (500-w) (388+t*86) (500+w) (388+t*86) (ink 0xb99e7b) (1.23+t)
  forM_ [-1,1] $ \s -> line (500+21*s) 387 (500+68*s) sea (ink 0xc5ac8c) 4
  forM_ [-1,1] $ \s -> do
    forM_ [0.22,0.54,0.86] $ \d -> translated (500+s*(31+46*d)) (394+86*d) $ do
      box (-3) (-18) 6 18 (ink 0x484c52)
      box (-5) (-20) 10 7 (ink 0x39434a)
      box (-3) (-19) 6 5 (ink 0xffc267)
      shape [(-8,-20),(0,-26),(8,-20)] (ink 0x344451)
      line 0 (-28) 0 (-24) (ink 0x5c5050) 1.8
    forM_ [0.05,0.21..1] $ \d ->
      canopy Rock (500+s*(42+49*d)) (400+67*d) (7+7*d) (6+d*3)
  torii 500 425 55
  jetty 555 907 463
  torii 822 sea 108
  shore 126 764
  shore 778 865

-- A small ship under repair. The boom has two chords, alternating
-- diagonals, a return line and a free hook above the deck.
crane :: Double -> Double -> Sketch s ()
crane x y = translated x y $ do
  let iron = ink 0x95432e
      truss = ink 0xdf7135
      base = ink 0x364856
  forM_ [-1,1] $ \s -> do
    line (s*37) 0 (s*11) (-101) base 6
    line (s*37+2) 0 (s*11+2) (-101) (ink 0x839196) 2
    line (s*34) (-10) (-s*16) (-72) base 2.6
  box (-23) (-109) 48 14 base
  box (-17) (-129) 29 25 truss
  box (-14) (-126) 24 11 base
  box (-11) (-125) 8 8 (ink 0xffc267)
  box 0 (-125) 8 8 (ink 0x83a6aa)
  box (-17) (-130) 32 3 (ink 0xf3a04d)
  forM_ [-1,1] $ \s -> do
    line (s*17) (-90) (s*12) (-107) base 2.14
    line (s*14) (-80) (s*23) (-107) base 2.14
  forM_ [-90,-86..(-1)] $ \v ->
    line (-3) v 3 v (ink 0x76574d) 1.1
  forM_ [-3,3] $ \u -> line u (-97) u 0 (ink 0x5e5351) 1.4
  path [(-65,-89),(3,-160),(146,-194)] base 1.45
  line 3 (-160) 3 (-125) iron 4
  line (-67) (-87) 145 (-195) iron 4.7
  line (-65) (-99) 145 (-205) truss 3.4
  forM_ [-64,-49..131] $ \u -> do
    let v = -132-u*0.5
    path [(u,v+11),(u+7.5,v-3.7),(u+15,v+3.5)] iron 1.8
  box (-68) (-91) 27 23 (ink 0x354653)
  box (-68) (-91) 27 3 (ink 0xb76137)
  forM_ [-62,-57..(-43)] $ \u -> box u (-88) 1.4 19 (ink 0x62727b)
  roundel 144 (-198) 4.3 (ink 0x594345)
  roundel 144 (-198) 2 (ink 0xe68542)
  line 144 (-199) 144 (-83) base 1.5
  line 139 (-197) 141 (-84) base 0.9
  box 139 (-87) 8 10 truss
  path [(143,-77),(143,-71),(148,-68),(151,-72)] base 2.3

shipyard :: Sketch s ()
shipyard = do
  _ <- coast Haze 20 ((124,sea) :| [(265,420),(308,403),(487,428),(553,450),(637,sea)])
  _ <- coast Grove 17 ((168,sea) :| [(224,433),(335,423),(391,451),(516,sea)])
  crane 485 449
  forM_ [(227,0x808d89),(338,0xa98c6e)] $ \(x,p) -> do
    box x 382 8 61 (fade 383 439 p 0x334951)
    box (x-1) 381 10 6 (ink 0x94422c)
  forM_ [(158,58,25),(215,88,35),(293,106,46),(399,58,23)] $ \(x,w,h) ->
    house x 452 w h 0x526b76
  forM_ [173,242,318,347] $ \x -> do
    box x 431 23 20 (ink 0x253949)
    forM_ [434,437..449] $ \y -> line (x+2) y (x+21) y (ink 0x465159) 1
    box (x-2) 430 27 2 (ink 0x9a7158)
    box (x+23) 430 1.2 21 (ink 0x958b80)
  quay 139 520 451
  jetty 456 887 462
  forM_ [555,585..748] $ \x -> line (x+3) 462 (x+5) 433 (ink 0x434c51) 4
  let deck = [(513,407),(565,417),(697,417),(769,395)]
  shape (deck ++ [(749,434),(708,457),(563,457),(541,442)]) (fade 406 458 0x624640 0x262f3f)
  shape [(534,431),(597,436),(700,435),(754,421),(730,448),(704,457),(563,457)] (ink 0x943f2d)
  forM_ [555,563..736] $ \x -> line x 419 (x+3) 435 (wash 0xcd895196) 1.4
  path deck (ink 0xfad297) 3
  path [(516,413),(564,424),(699,424),(765,402)] (ink 0xda9669) 1.6
  forM_ [558,571..706] $ \x -> roundel x 429 1.54 (ink 0x1e3140)
  box 543 395 73 21 (fade 395 416 0xf3daa4 0xb7a088)
  box 565 378 44 19 (ink 0xffdfac)
  box 539 393 82 4 (ink 0x45535c)
  box 561 376 51 3 (ink 0x975337)
  forM_ [569,579..602] $ \x -> do
    box x 381 7 8 (ink 0x43505b)
    box x 381 5 4 (ink 0x78979f)
  forM_ [549,561..610] $ \x ->
    box x 402 6 7 (ink 0x314752)
  box 550 363 12 29 (ink 0xbd5d34)
  box 550 363 12 8 (ink 0x304555)
  box 550 371 12 4 (ink 0xf9ce89)
  line 585 376 584 345 (ink 0x354a57) 1.5
  box 576 353 20 1.6 (ink 0x43474e)
  forM_ [525,533..699] $ \x ->
    line x 408 x 418 (ink 0x383e44) 1.3
  line 522 407 697 407 (ink 0x3b4750) 1.29
  line 710 412 709 353 (ink 0x3a454d) 2.1
  wire (708,354) (767,397) 2.8
  wire (708,354) (608,393) 5
  forM_ [467,479..515] $ \x -> do
    box x 447 12 12 (ink 0x93593e)
    box (x+1) 448 9 1.4 (ink 0xe6af76)
    line x 447 (x+11) 458 (ink 0x634537) 1.4
  pennant 844 462 54
  dinghy 787 sea 0xbc6543
  shore 135 527
  shore 556 810

steeple :: Double -> Double -> Sketch s ()
steeple x y = translated x y $ do
  let level = -89
  box (-16) level 32 (-level) (fade level 0 0xf6dba7 0xbe9e83)
  box (-16) level 11 (-level) (fade level 0 0x948e84 0x5c6c76)
  forM_ [-13,-4,13] $ \u -> line u level u (-1) (wash 0x8d644e69) 1.5
  forM_ [-81,-74..(-1)] $ \v -> box (-15) v 9 1.3 (wash 0xc0af967d)
  shape [(-22,level),(0,-156),(22,level)] (ink 0x4f817d)
  shape [(-22,level),(0,-156),(-3,level)] (ink 0x32485c)
  line 0 (-156) 9 level (ink 0x92a798) 1.15
  line 0 (-156) 22 level (ink 0xbeb077) 1.8
  box (-20) level 40 4 (ink 0x664944)
  box (-19) (level+34) 38 3 (ink 0xffe1a5)
  forM_ [-10,2,10] $ \u -> do
    shape (arch u (level+28) 3.2 14 4.5) (ink 0x3c4951)
    line (u-3.3) (level+28) (u-3.3) (level+14) (ink 0xc7996c) 1.1
  roundel 4 (level+49) 6 (ink 0x5b5458)
  roundel 4 (level+49) 4.8 (ink 0xffe9b2)
  path [(4,level+45),(4,level+49),(7,level+50)] (ink 0x544851) 0.89
  shape (arch 4 0 5 18 6) (ink 0x433e41)
  path (arch 4 0 6.4 18 7.5) (ink 0x8e6956) 1.35
  line 4 (-21) 4 0 (ink 0xa3714b) 1.8
  line 0 (-151) 0 (-172) (ink 0x3b4d52) 1.8
  line (-5) (-166) 5 (-166) (ink 0x3b4d52) 1.6

belfry :: Sketch s ()
belfry = do
  _ <- coast Haze 20 ((143,sea) :| [(243,410),(304,391),(492,416),(578,389),(709,415),(834,sea)])
  h <- coast Pasture 13 ((191,sea) :| [(328,413),(424,358),(483,351),(553,366),
                (616,403),(672,431),(804,sea)])
  fields h 320 690
  forM_ [(364,74),(380,91),(403,64),(531,92),(551,72),(565,76)] $ \(x,v) ->
    cedar x (h x+19) v
  house 422 365 99 42 0xa35439
  forM_ [432,445,458] $ \x -> do
    shape (arch x 356 4.8 17 5) (ink 0x2c414d)
    path (arch x 356 5.4 17 6) (ink 0xffd690) 1.36
    box (x-2.4) 338 4.8 15 (ink 0xffc267)
  steeple 477 360
  house 492 369 46 32 0xbc5d37
  box 406 365 141 11 (ink 0xb39675)
  line 408 365 548 365 (ink 0xffdf9e) 2.1
  forest Grove (\x -> 376+0.002*(x-470)*(x-470)) 358 594 22
  village 327 603 (\x -> 411+0.0015*(x-465)*(x-465)) 1.1
  a <- coast Rock 10 ((178,sea) :| [(270,434),(386,416),(439,401),(493,399),
               (601,419),(689,449),(810,sea)])
  forest Rock a 235 680 17
  forM_ [284,309,392,538,642,662,722] $ \x -> do
    v <- range 38 93
    cedar x (a x+11) v
  village 442 593 (\x -> 449+3*sin (x/18)) 0.97
  quay 357 646 451
  jetty 629 854 464
  dinghy 753 sea 0xb45133
  shore 181 804

-- Suspended between two ledges, the path descends to the spray.
footbridge :: Double -> Double -> Double -> Sketch s ()
footbridge a b y = do
  let rope x = y+34*(1-(((x-a)/(b-a)*2-1)^(2::Int)))
      spanAt dy = [(x,rope x+dy) | x <- [a,a+3..b]]
  forM_ [a,b] $ \u -> do
    line u (y+18) u (y-37) (ink 0x413843) 4.7
    line (u+2) (y+16) (u+2) (y-37) (ink 0xbfa17a) 1.3
  path (spanAt 0) (ink 0x393743) 5
  path (spanAt (-2)) (ink 0xa87d5f) 1.84
  steps a b (pure 9) $ \x -> do
    let v = rope x
    line x v x (v-24) (ink 0x524745) 1.11
    line (x-2) (v-2) (x+2) (v-2) (ink 0xe1b377) 1.48
  path (spanAt (-24)) (ink 0x3c4048) 1.86
  path (spanAt (-17)) (ink 0x3c4048) 0.83
  forM_ [a,b] $ \x -> do
    line (x-3.2) (y-27) (x+3.2) (y-27) (ink 0xffdda1) 2.25
    line (x-3.2) (y-3) (x+3.2) (y-3) (ink 0xd9b582) 1.6
  wire (a-37,y-2) (a,y-27) 1.25
  wire (b,y-27) (b+33,y-10) 2

cascade :: Sketch s ()
cascade = do
  _ <- coast Haze 45 ((150,sea) :| [(265,359),(398,261),(469,283),(527,294),
             (614,230),(688,245),(779,357),(859,sea)])
  _ <- coast Grove 34 ((152,sea) :| [(256,369),(413,298),(498,345),(601,293),(718,317),(870,sea)])
  _ <- coast Rock 13 ((232,sea) :| [(314,368),(418,323),(462,341),(537,334),
             (596,314),(675,343),(748,sea)])
  shape [(459,332),(515,327),(522,342),(514,367),(525,417),
         (544,sea),(427,sea),(466,426),(476,344)] (fade 329 sea 0x8ebfb7 0x548491)
  shape [(477,334),(511,332),(513,355),(499,405),(503,444),(512,471),
         (455,466),(476,413),(483,367)] (fade 334 sea 0xfff2d1 0x9fcdcf)
  forM_ (Botany.scatter 29 47 (35,5)) $ \(Botany.Sprig (u,v) _ size) ->
    oval (487+u) (333+v) (size*7) (size*1.87) (wash 0xb8dfce9b) (-0.07)
  replicateM_ 136 $ do
    x <- range 472 516
    y <- range 333 465
    len <- range 5 55
    w <- range 0.42 4.1
    let fall v = x - (v-334)*0.135 + (x-492)*(v-334)*0.008
    p <- wash <$> pick (0xfffde093 :| [0xcbe6da90,0x4e8f9e56,0xffffe041])
    let v = min sea (y+len)
    line (fall y) y (fall v) v p w
    line (fall y+w*0.54) y (fall v+w*0.54) v (wash 0xfaf6ce66) 0.78
  a <- coast Rock 38 ((103,sea) :| [(173,421),(234,356),(312,283),(333,264),
          (373,272),(403,322),(444,331),(452,374),(423,446),(447,sea)])
  b <- coast Rock 34 ((514,sea) :| [(558,416),(556,321),(598,309),(629,253),
           (667,235),(711,278),(746,326),(792,416),(913,sea)])
  forest Grove a 156 409 22
  forest Rock b 558 820 29
  forest Grove ((+46) . a) 264 408 15
  forest Grove ((+50) . b) 559 772 17
  forM_ [(245,81),(300,90),(353,55),(384,71)] $ \(x,h) -> cedar x (a x+6) h
  forM_ [(608,63),(647,69),(715,99),(738,60)] $ \(x,h) -> tree Grove x (b x+4) h (-0.52)
  footbridge 382 607 327
  _ <- coast Grove 22 ((111,sea) :| [(267,412),(336,395),(388,445),(449,sea)])
  _ <- coast Grove 26 ((534,sea) :| [(625,371),(717,339),(773,389),(887,sea)])
  forest Rock (\x -> 447+8*sin (x/40)) 180 394 28
  forest Rock (\x -> 432+18*sin (x/37)) 582 816 31
  forM_ [686,710,758,782] $ \x -> tree Rock x (397+0.176*(x-712)) 63 (-0.4)
  forM_ [(323,411),(350,431),(576,435)] $ \(x,y) -> tree Grove x y 54 (-0.34)
  replicateM_ 126 $ do
    x <- range 420 546
    v <- random
    w <- range 2 19
    oval x (472-22*v*v) w (w*0.45) (wash 0xcbf2ec24) 0
  forM_ (Botany.scatter 77 134 (57,24)) $ \(Botany.Sprig (u,v) _ size) ->
    roundel (481+u) (456+v) (size*0.92) (wash 0xe9f9da8f)
  shore 110 909

-- Delphiniums and hot-coloured banks at the feet of the glass houses.
flowers :: Crest -> Double -> Double -> NonEmpty Word32 -> Sketch s ()
flowers row a b petals = do
  steps a b (range 2 7) $ \x -> do
    let y = row x
    w <- range 3 11
    h <- range 3 8
    oval x y w h (ink 0x59774d) (-0.26)
    p <- ink <$> pick petals
    forM_ [1..8::Int] $ \_ -> do
      u <- range (-w) w
      v <- range (-h) (0.6*h)
      r <- range 0.78 2.05
      oval (x+u) (y+v) (r*1.4) r p (-0.49)
      roundel (x+u+0.65) (y+v-0.65) (r*0.36) (wash 0xffeda6ac)

-- Palm fronds lie behind the ribs. A wash of sky over the plants
-- unifies the glazing while keeping the two sides of a pane distinct.
palms :: Double -> Double -> Sketch s ()
palms w h = do
  forM_ [-0.62,-0.31,0.05,0.34,0.65] $ \u -> do
    let x = w*u
        top = -h*(0.72+0.28*sin (u*22+h))-0.41*w
        offset = w*0.12*sin (u*34)
        leaf = wash 0x225851ad
    line x (-5) (x+offset) top leaf 2.87
    forM_ [-1,1] $ \s ->
      forM_ [0,0.34,0.74,1] $ \t -> do
        let tip = x+offset
            dx = s*w*(0.12+0.19*t)
            dy = w*(t*0.56-0.3)
        shape [(tip,top),(tip+dx*0.41,top+dy*0.43-w*0.073),
               (tip+0.75*dx,top+dy*0.6-w*0.062),(tip+dx,top+dy),
               (tip+0.7*dx,top+dy*0.73),(tip+0.39*dx,top+dy*0.46+w*0.04)] leaf
  forM_ (Botany.scatter (round h) 90 (w*0.95,h*0.31)) $ \(Botany.Sprig (x,y) _ size) ->
    oval x (y-h*0.33) (w*size*0.061) (w*size*0.104) (wash 0x1e544cc8) (-0.65)

pavilion :: Double -> Double -> Double -> Double -> Sketch s ()
pavilion x y r h = translated x y $ do
  let level = -h
      pane = fade (level-r) 0 0x96c8bf 0x325065
      profile = arch 0 0 r h r
  shape profile pane
  clipped (-r+2) (level-r*0.47) (2*r-4) (h+r*0.47) (palms r h)
  shape profile (vertical (level-r) 0 ((0,rgba 0xfff6bcb3):|[(0.5,rgba 0x87c4c37a),(1,rgba 0x5488976a)]))
  forM_ [-0.9,-0.716..0.97] $ \u -> do
    let v = level-r*sqrt (1-u*u)
    line (u*r) 0 (u*r) v (ink 0xeadbb2) (r*0.033)
    line (u*r+0.9) (level-1) (u*r+0.9) (v+0.7) (wash 0xfffae580) 1
    line (u*r+2.3) (level+3) (u*r+2.3) (-6) (wash 0xa0d5c65a) 2.7
  forM_ [-0.77,-0.45,-0.27,0,0.44] $ \v -> do
    let w = if v<0 then r*sqrt (1-v*v) else r
    line (-w) (level+v*r) w (level+v*r) (ink 0xf6dcb3) 1.7
  path profile (ink 0x3c5761) 3.44
  path profile (ink 0xf9d7a2) 1.53
  forM_ [0.22,0.55,0.83] $ \f -> do
    path (arch 0 0 (r*f) h r) (wash 0x38738277) 1.55
    translated 0.82 0 $ path (arch 0 0 (r*f) h r) (wash 0xffeca7a3) 0.8
  box (-r) (-10) (2*r) 9.8 (ink 0x878479)
  box (-r) (-11) (2*r) 2 (ink 0xffda9a)
  forM_ [-0.59,-0.23,0.56] $ \u ->
    line (u*r) (-h*1.44) ((u-0.23)*r) (-h*1.01) (wash 0xfff5d8a6) 1.9
  line 0 (level-r) 0 (level-r-11) (ink 0x38505c) 1.35
  roundel 0 (level-r-10) 2.1 (ink 0xb18857)
  when (r>70) $ do
    shape (arch 0 0 18 32 19) (ink 0x285662)
    path (arch 0 0 20 33 20) (ink 0xf3d493) 4.24
    line 0 (-49) 0 0 (ink 0xdaa874) 3
    forM_ [-12,5] $ \u -> box u (-33) 8 23 (ink 0xffc267)
    roundel 0 (-44) 4.1 (ink 0xffebaa)
    path [(-23,-29),(23,-29)] (ink 0x815947) 2.1

glasshouse :: Sketch s ()
glasshouse = do
  hill <- coast Grove 14 ((140,sea) :| [(231,426),(311,401),(445,412),(617,392),(737,403),(872,sea)])
  forM_ [(231,83),(257,119),(349,95),(462,77),(669,119),(735,96),(756,71)] $ \(x,h) ->
    tree Grove x (hill x+10) h (-0.47)
  forM_ [(327,50,36),(419,56,44),(632,63,41),(710,46,26),(522,76,61)] $ \(x,w,h) ->
    pavilion x 423 w h
  _ <- coast Pasture 13 ((121,sea) :| [(188,447),(316,421),(453,418),(555,404),(731,420),(847,439),(900,sea)])
  forest Grove (\x -> 422+0.0006*(x-504)*(x-504)) 273 736 19
  clipped 0 0 1024 sea $ do
    let warm = 0xf6aa52 :| [0xe47a45,0xdd7047,0xeb845c,0xffdf7a]
        cool = 0x7389b5 :| [0x9a91bd,0xcab9e3,0x9d91c0,0xffe9bb]
    forM_ [(175,339,warm),(345,567,cool),(593,794,warm)] $ \(a,b,p) ->
      flowers (\x -> 431+8*sin (x/39)+0.00023*(x-530)*(x-530)) a b p
    flowers (\x -> 453+8*sin (x/31)) 244 631 warm
    flowers (\x -> 449+5*sin (x/32)) 586 804 cool
  foot <- coast Rock 4 ((122,sea) :| [(319,460),(490,455),(706,456),(899,sea)])
  forest Rock foot 224 810 9
  shape [(514,404),(532,404),(568,sea),(487,sea)] (fade 404 sea 0xc29a74 0x675b56)
  forM_ [0,0.06..1] $ \f -> do
    let y = 405+f*70
    line (514-f*26) y (532+35*f) y (ink 0xd5b080) 1.58
  forM_ [0,0.5,1] $ \v -> do
    canopy Rock (503-28*v) (411+54*v) 12 8
    canopy Grove (548+34*v) (413+51*v) 13 12
  shore 140 887

-- Each cluster on the ferry tree belongs to a projected branch.
-- Rust, rose and honey collect on the outer leaves.
oldTree :: Double -> Double -> Sketch s ()
oldTree x y = translated x y $ do
  key <- floor <$> range 0 100000000
  let site = Botany.Site 228 1 (-0.45,0.3) (0.62,0.4)
      habit = Botany.Habit 1.54 0.045 0.38 0.73 1.05
      Botany.Tree branches crowns = Botany.grow Botany.Near key habit site
      depth (Botany.Crown _ (_,_,z) _ _) = z
  shape [(-29,5),(-15,-1),(-7,-28),(8,-28),(15,-3),(36,4)] (ink 0x453e43)
  forM_ branches $ \(Botany.Branch branchKey _ _ (a,b,c) (d,e,f) r s) -> do
    let u = 0.14*c-b
        v = 0.14*f-e
        bow = 0.61*r*sin (fromIntegral branchKey*2.31+1)
        n = max 0.01 (sqrt ((v-u)^(2::Int)+(d-a)^(2::Int)))
        point t offset =
          let z = (r+(s-r)*t)*offset+4*bow*t*(1-t)
          in (a+(d-a)*t+(u-v)*z/n, u+(v-u)*t+(d-a)*z/n)
        edge offset = [point t offset | t <- [0,0.25..1]]
    shape (edge (-1) ++ reverse (edge 1)) (ink 0x363a47)
    roundel a u (max 0.59 r) (ink 0x363a47)
    when (r>1.2) $ do
      path (edge 0.69) (wash 0x9d6649d9) (r*0.32)
      path (edge 0.26) (wash 0x844f408b) (r*0.25)
      forM_ [-0.48,-0.08,0.78] $ \z ->
        path [point 0.11 z,point 0.38 (z+0.06),point 0.86 (z-0.04)] (wash 0xffb96767) (r*0.077)
  forM_ (sortOn depth crowns) $ \(Botany.Crown _ (a,b,c) (r,s,_) _) -> do
    let v = 0.14*c-b
    p <- pick (0xb0422b :| [0xc3622d,0xbd4b35,0xb46033,0xe28b32])
    let shade = if c < 0 then 0x603c44 else 0x743b36
        body = fade (v-1.23*s) (v+s) p shade
    oval a v (1.47*r) (1.03*s) body (-0.09)
    forM_ (Botany.scatter (key+round b) 10 (r*1.53,s*0.83)) $ \(Botany.Sprig (u,w) angle size) ->
      oval (a+u) (v+w) (r*0.52*size) (s*0.59*size) body (0.38*sin angle)
    forM_ (Botany.scatter (key+round a) 78 (r*2.09,s*1.32)) $ \(Botany.Sprig (u,w) angle size) -> do
      let sun = 0.46*u/r-w/s+0.44*sin angle
          pigment | sun>1.1 = 0xffc24bdc
                  | sun>0.59 = 0xf78b31b0
                  | sun>0.14 = 0xe4692eb7
                  | sun> -0.62 = 0xa43b2cba
                  | otherwise = 0x733135a3
      dab (a+u) (v+w) (size*5.59) (size*4.2) (wash pigment)
      when (sun>0.81) $ do
        oval (a+u+2) (v+w-1) (size*2.32) (size*0.81) (wash 0xffd46ac7) (-0.7)
        dab (a+u-4) (v+w-2) (size*2.87) (size*1.72) (wash 0xffd176af)

waiting :: Double -> Double -> Sketch s ()
waiting x y = translated x y $ do
  forM_ [0,21] $ \u -> box u (-6) 2.5 7 (ink 0x314958)
  box (-3) (-7) 30 2.5 (ink 0xb3774e)
  box (-3) (-12) 30 3 (ink 0x7e5547)
  shape [(10,-8),(10,-16),(16,-18),(19,-10),(21,-8)] (ink 0xd66035)
  path [(14,-8),(21,-8),(24,0)] (ink 0x273647) 2.8
  roundel 14 (-20) 3.4 (ink 0x594047)
  oval 14 (-21) 6 1.3 (ink 0xefac50) 0.09
  box 29 (-8) 8 8 (ink 0x914634)
  box 32 (-8) 1.3 8 (ink 0xe09c5b)

ferry :: Sketch s ()
ferry = do
  _ <- coast Pasture 11 ((194,sea) :| [(284,443),(367,407),(489,409),(579,443),(646,sea)])
  forest Grove (\x -> 446+12*sin (x/34)) 302 551 24
  oldTree 418 412
  house 493 441 65 29 0x96503e
  house 551 447 38 19 0x5a7f84
  post 594 454 69
  post 694 459 64
  wire (594,385) (694,395) 14
  jetty 587 873 459
  waiting 711 459
  pennant 821 459 41
  cliff <- coast Rock 14 ((164,sea) :| [(262,449),(356,416),(414,404),(454,417),
                     (499,438),(567,442),(592,447),(631,sea)])
  forest Rock cliff 221 466 16
  forest Grove (\x -> 447+6*sin (x/13)) 461 588 12
  quay 517 642 455
  dinghy 747 sea 0xc35c36
  forM_ (Botany.scatter 412 64 (60,10)) $ \(Botany.Sprig (u,v) _ r) ->
    oval (405+u) (426+v-u*0.06) (2.6*r) (1.1*r) (wash 0xef8c32b8) (-0.18)
  shore 174 641
  shore 717 778
