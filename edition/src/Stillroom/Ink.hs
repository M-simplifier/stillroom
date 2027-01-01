{-# LANGUAGE DataKinds #-}

-- | Draw the controls directly in their own small rectangles. Local distances
-- are measured in the same units as the pointer layout. Nothing is drawn on
-- the rest of the image, including while the controls fade.
module Stillroom.Ink (Brush, withBrush, overlay) where

import GameIO.Graphics
import GameIO.Graphics.Program
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import Stillroom.Desk qualified as D

type Brush = Program Vec4
type Distance a = S.F a Float
type Point a = S.F a Vec2

withBrush :: Renderer -> (Brush -> IO b) -> IO b
withBrush renderer = withProgram renderer OverlayBlend
  ((,) defaultVertexShader <$> (marks <$> parameter id))

-- A short line with round ends.
line :: Point a -> Point a -> Point a -> Distance a
line p a b =
  letExpr (p-a) $ \u -> letExpr (b-a) $ \v ->
    S.norm (u-S.scale (S.saturate (S.dot u v / S.dot v v)) v)

-- The horizon from the app icon, with a play triangle in the rising sun.
sunrise :: Point a -> Distance a
sunrise p =
  letExpr (p + S.v2 0 1) $ \q ->
  letExpr (S.x q) $ \x -> letExpr (S.y q) $ \y ->
    let cap = S.norm (S.v2 x (S.minE 0 y)) - 15
        arc = S.norm (S.v2 cap (S.maxE y 0)) - 0.87
        water h w = S.norm (S.v2 (S.maxE 0 (abs x-w)) (y-h)) - 0.87
        sail = S.maxE (-3.4-x) (0.48*x + 0.877*abs (y+6.1) - 2.65)
    in minimumOf arc [sail,water 2.5 19,water 8 12,water 13 5]

minimumOf :: Distance a -> [Distance a] -> Distance a
minimumOf = foldr S.minE

speaker :: Point a -> Distance a -> Distance a
speaker p status =
  letExpr (S.v2 (S.x p) (abs (S.y p))) $ \q ->
  letExpr (S.v2 (S.x q - 1.6) (S.y q)) $ \wave ->
    let horn = minimumOf (line q (S.v2 (-10) 0) (S.v2 (-10) 3.35))
          [ line q (S.v2 (-10) 3.35) (S.v2 (-6.3) 3.35)
          , line q (S.v2 (-6.3) 3.35) (S.v2 (-1) 7.8)
          , line q (S.v2 (-1) 7.8) (S.v2 (-1) 0) ]
        arc r = S.maxE (abs (S.norm wave - r)) (0.73*S.y wave - 0.68*S.x wave)
        cross = line (S.v2 (abs (S.x q-6.5)) (S.y q)) (S.v2 0 0) (S.v2 3.3 3.3)
        fault = S.minE (line p (S.v2 6.6 (-6)) (S.v2 6.6 1.2))
                       (S.norm (p - S.v2 6.6 5) - 0.42)
        waves = S.choose (Compare Less status 0.5) (arc 4.3) (S.minE (arc 4.3) (arc 8.5))
        sign = S.choose (Compare Less status (-1)) fault
                 (S.choose (Compare Less status 0) cross waves)
    in S.minE horn sign - 0.9

-- Opposing corners turn inward on the way out of full screen.
frame :: Point a -> Distance a -> Distance a
frame p inside =
  letExpr (abs p - S.v2 6.6 5.6) $ \q ->
  letExpr (S.scale (1-2*inside) q) $ \u ->
    let arm v w = S.norm (S.v2 (v-2.65) (S.maxE 0 (abs w-2.65)))
    in S.minE (arm (S.x u) (S.y u)) (arm (S.y u) (S.x u)) - 0.91

-- One shared brush. The vertex tint carries the kind of mark, its hover
-- weight and the half-length of the track. UV is local to each rectangle.
marks :: UniformSlot -> FragmentShader
marks controls = FragmentShader $
  letExpr (Uniform controls) $ \state ->
  letExpr (S.x state) $ \level ->
  letExpr (S.y state) $ \sound ->
  letExpr (S.x InterpolatedColor) $ \kind ->
  letExpr (S.y InterpolatedColor) $ \hot ->
  letExpr (S.z InterpolatedColor) $ \radius ->
  letExpr InterpolatedUV $ \p ->
  letExpr ((2*level-1)*radius) $ \end ->
  letExpr (S.norm (p-S.v2 end 0)) $ \knob ->
  letExpr (S.norm (S.v2 (S.maxE 0 (abs (S.x p)-radius)) (S.y p))) $ \rail ->
  letExpr (S.choose (Compare Less sound 0) (abs (knob-3.75)-0.9)
               (knob-3.6-1.05*hot)) $ \thumb ->
  letExpr (S.minE thumb (S.maxE (rail-0.85) (4.1-knob))) $ \slider ->
  letExpr (S.scale (1-0.13*hot) p) $ \mark ->
  letExpr (S.branch (Compare Less kind 0.5) (sunrise p)
    (S.branch (Compare Less kind 1.5) (speaker mark sound)
      (S.branch (Compare Less kind 2.5) slider (frame mark (S.z state))))) $ \d ->
  letExpr (S.coverage d) $ \shape ->
  letExpr (S.choose (Compare Less (abs (kind-2)) 0.25)
    (S.choose (Compare Greater knob 4.3)
      (S.choose (Compare Less sound 0) 0.34 (S.mix 1 0.41 (S.smoothstep (end-1) (end+1) (S.x p)))) 1)
    1) $ \tone ->
  letExpr (shape * tone * (0.94+0.06*hot)) $ \ink ->
  letExpr ((1-S.smoothstep 0 4.2 d) * 0.42 * (1-ink)) $ \shade ->
    let ivory = S.mix (S.v3 1 0.975 0.87) (S.v3 1 0.88 0.57) hot
        deep = S.v3 0.015 0.075 0.11
        opacity = ink+shade
        colour = S.mix deep ivory (ink / S.maxE 0.0001 opacity)
    in S.rgba colour (S.w state*opacity)

overlay :: Brush -> D.Layout -> Bool -> D.Desk -> [OverlayBatch]
overlay brush l available desk
  | D.view desk == D.Clear = []
  | otherwise = [OverlayBatchWith Nothing (programMaterial brush) (bind brush state) strokes]
  where
    (a,b) = D.track l
    s = D.scale l
    half = (b-a)/(2*s)
    asFloat True = 1
    asFloat False = 0
    hot t = asFloat (D.hover desk == Just t)
    gain = fromIntegral (D.gain desk)/100
    sound | not available = -2
          | D.silent desk || D.gain desk==0 = -1
          | otherwise = gain
    state = Vec4 gain sound (asFloat (D.expanded desk)) (D.strength desk)
    patch kind emphasis x w =
      let corner u v = Vertex (x+s*u) (D.baseline l+s*v) 0 u v (Color kind emphasis half 1)
          atLeft = corner (-w)
          atRight = corner w
      in [atLeft (-23),atRight (-23),atRight 23,atLeft (-23),atRight 23,atLeft 23]
    strokes = patch 1 (hot D.Loudspeaker) (D.speaker l) 20
           ++ patch 2 (hot D.Slider) ((a+b)/2) (half+11)
           ++ if D.view desk == D.Controls
              then patch 0 0 (D.seal l) 26 ++ patch 3 (hot D.Screen) (D.corners l) 20
              else []
