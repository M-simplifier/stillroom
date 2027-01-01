{-# LANGUAGE DataKinds #-}

-- | Light belongs to the world, not to the menu. A single Vulkan pass
-- interprets the same plates on paper and through an open window.
module Stillroom.Light (expose) where

import GameIO.Graphics (Vec2, Vec3, Vec4)
import GameIO.Graphics.Atmosphere qualified as Air
import Utsuroi.Optics qualified as Optics
import Utsuroi.Signal (Ops(..))
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S

type Ray a = S.F a Float
type Colour a = S.F a Vec3
type Point a = S.F a Vec2

-- Keep the texture lookup well-defined even outside the plate. In particular
-- filtering the edge of a cliff cannot paint a stripe across the ocean.
paint :: TextureSlot -> Point a -> Point a -> Ray a -> Colour a -> Colour a
paint layer uv extent opacity under =
  letExpr (SampleAt layer (S.saturate uv)) $ \ink ->
  letExpr (S.minE uv (extent-uv)) $ \edge ->
    S.mix under (S.xyz ink) (S.w ink * opacity * S.smoothstep 0 0.0015 (S.minE (S.x edge) (S.y edge)))

spot :: Ray a -> Ray a -> Ray a -> Ray a
spot x y radius = exp (negate (x*x+y*y)/(radius*radius))

type Data4 a = S.F a Vec4

luma :: Colour a -> Ray a
luma c = S.dot c (S.v3 0.26 0.61 0.13)

-- A passing train belongs to this bridge. Its position is a function of
-- the bridge's journey through the frame, so it stops at the same instant.
carriages :: TextureSlot -> Ray a -> Point a -> Data4 a
carriages details centre local =
  letExpr (S.x local) $ \x ->
  letExpr (x - (393 + 0.47*(centre-800))) $ \u ->
  letExpr (S.y local - 337) $ \v ->
  letExpr (S.smoothstep 286 310 x * (1-S.smoothstep 731 753 x)) $ \cut ->
  letExpr (SampleAt details (S.saturate ((S.v2 (620+u) (690+v))/S.v2 1700 1040))) $ \train ->
  let box = S.smoothstep (-15) (-6) u * (1-S.smoothstep 247 258 u)
          * S.smoothstep (-57) (-52) v * (1-S.smoothstep 4 12 v)
  in S.rgba (S.xyz train) (S.w train*cut*box)

-- One plate for the object and its reflection. Fold about the waterline
-- before sampling, displace the submerged half by the local wave field.
bank :: TextureSlot -> TextureSlot -> Data4 a -> Point a -> Ray a -> Ray a -> Ray a -> Ray a -> Colour a -> Colour a
bank layer details place p ripple dark cloud day under =
  letExpr (S.y p - S.y place) $ \h ->
  letExpr (S.smoothstep (-2) 7 h) $ \mirror ->
  letExpr (1024/S.z place) $ \ratio ->
  letExpr (S.v2 (512 + (S.x p-S.x place)*ratio + ripple*mirror*38)
               (475 - abs h*ratio + mirror*(ripple*17-3))) $ \local ->
  letExpr (local / S.v2 1024 512) $ \uv ->
  letExpr (SampleAt layer (S.saturate uv)) $ \ink ->
  letExpr (S.branch (Compare Less (S.w place) 0)
      (carriages details (S.x place) local) (S.v4 0 0 0 0)) $ \coach ->
  letExpr (S.mix (S.xyz ink) (S.xyz coach) (S.w coach)) $ \rgb ->
  letExpr (S.saturate ((ratio-0.81)*2.28)) $ \distance ->
  letExpr (S.mix (S.v3 0.62 0.74 0.78) (S.v3 0.18 0.32 0.5) dark) $ \mist ->
  letExpr (S.mix (rgb * S.v3 1.07 0.97 0.90) (rgb * S.v3 0.94 1.06 1.10) day) $ \warm ->
  letExpr (S.mix warm (rgb * S.v3 0.32 0.46 0.62 + S.v3 0.009 0.03 0.07) dark) $ \lit ->
  letExpr (sqrt (S.through (Air.fog (0.13+cloud*0.2) (mist*mist) (distance+0.42*cloud)) (lit*lit))) $ \haze ->
  letExpr (S.x local - 684) $ \lx ->
  letExpr (S.y local - 206) $ \ly ->
  letExpr (S.maxE 0 (S.w place) * (spot lx ly 4.4 + 0.68*spot lx ly 19 + 0.22*spot lx ly 62)) $ \lens ->
  letExpr (S.smoothstep 0.82 0.99 (S.x rgb) * S.smoothstep 0.21 0.35 (S.y rgb - S.z rgb)
             * S.smoothstep 238 310 (S.y local)) $ \lamps ->
  letExpr (S.saturate (S.maxE (S.w ink) (S.w coach)+0.28*lens)) $ \alpha ->
  letExpr (S.mix haze (S.mix haze under 0.52) mirror) $ \pigment ->
  letExpr ((0.70*lamps + lens) * (0.13 + 0.94*dark + 0.21*cloud) * (1-0.37*mirror)) $ \litUp ->
  let edge = S.smoothstep 0 3 (S.minE (S.y local) (S.minE (S.x local) (1024-S.x local)))
      fade = 1 - mirror*(0.38+0.62*S.smoothstep 0 222 h)
      glow = S.scale litUp (S.v3 1 0.65 0.26)
  in S.mix under (pigment+glow) (alpha*fade*edge)

-- Highlights are narrow near the horizon. The lighthouse and every other
-- shore use this very ripple field, so their reflections share the swell.
water :: Point a -> Colour a -> Ray a -> Ray a -> Ray a -> Ray a -> Ray a -> Ray a -> Ray a -> Colour a
water p original crest shimmer wind dark day cloud sx =
  letExpr (S.saturate ((S.y p - 499) / 402)) $ \depth ->
  letExpr ((S.x p-sx) / (46+depth*172)) $ \across ->
  letExpr (exp (negate (across*across) * 0.69)) $ \pillar ->
  letExpr (S.smoothstep 0.68 0.84 (crest*0.62 + shimmer*0.38 + 0.18*pillar + wind*0.047)) $ \glints ->
  letExpr (S.mix (S.v3 1 0.71 0.39) (S.v3 0.49 0.86 0.96) day) $ \sun ->
  letExpr (S.mix sun (S.v3 0.55 0.83 0.99) dark) $ \tint ->
  letExpr (S.mix original (original*S.v3 0.44 0.93 1.09 + S.v3 0.022 0.047 0.08) day) $ \turquoise ->
  letExpr (S.mix turquoise (S.v3 0.009 0.041 0.11 + original*S.v3 0.19 0.39 0.54) dark) $ \depths ->
  letExpr (S.mix depths (S.v3 0.07 0.125 0.175 + S.scale (luma depths) (S.v3 0.56 0.69 0.73)) cloud) $ \dull ->
  let fleck = (crest+shimmer-1)*0.082 + glints*(0.087+0.7*pillar)*(1-0.35*depth)
      reflection = pillar*(0.43-0.37*depth)*(1-day*0.65)
      sheen = S.scale ((fleck+reflection)*(1-0.76*cloud)) tint
  in dull + sheen

firmament :: Point a -> Colour a -> Ray a -> Ray a -> Ray a -> Ray a -> Ray a -> Ray a -> Colour a
firmament p rgb sx sy dark day rain gleam =
  letExpr (S.x p-sx) $ \dx ->
  letExpr (S.y p-sy) $ \dy ->
  letExpr (S.norm (S.v2 dx dy)) $ \radius ->
  letExpr (S.y p) $ \y ->
  letExpr (luma rgb) $ \v ->
  letExpr (S.smoothstep 65 496 y) $ \d ->
  letExpr (S.mix (S.v3 0.08 0.49 0.66) (S.v3 0.99 1.0 0.96) (S.smoothstep 0.41 0.94 v)) $ \aqua ->
  letExpr (S.mix rgb (S.mix aqua rgb 0.19) day) $ \paper ->
  letExpr (S.mix (S.v3 0.016 0.045 0.135) (S.v3 0.21 0.43 0.67) (v*v*d+v*0.12)) $ \dusk ->
  letExpr (S.noise2 (S.scale 0.25 p)) $ \dust ->
  letExpr (S.smoothstep 0.935 0.997 dust * (1-S.smoothstep 100 372 y)) $ \stars ->
  letExpr (S.mix paper (dusk + S.splat (stars*0.72)) dark) $ \base ->
  letExpr (S.mix base (S.v3 0.064 0.125 0.19 + S.scale (luma base) (S.v3 0.7 0.75 0.78)) (0.95*rain)) $ \cast ->
  letExpr (S.mix (S.v3 1 0.58 0.22) (S.v3 0.51 0.82 1) dark) $ \tint ->
  letExpr (S.mix (S.v3 1.05 1.045 0.971) (S.v3 0.93 0.99 1) dark) $ \white ->
  letExpr (gleam*(1-0.97*rain)) $ \power ->
  letExpr (39 - 10*dark) $ \r ->
  let haze = (0.24 * spot dx dy 103 + 0.12 * spot dx dy 273) * (1-0.56*day-0.35*dark)
      glow = S.scale (haze*power) tint
      disc = (1-S.smoothstep (r-1) (r+1) radius)*power
  in S.mix (cast + glow * (1-S.scale 0.61 cast)) white disc

-- Soft tracks of water on the glass are slower than the rain beyond it.
drizzle :: Point a -> Ray a -> Ray a
drizzle p t =
  letExpr (S.v2 (S.x p - 0.29*S.y p) (S.y p)) $ \q ->
  letExpr (S.noise2 (q / S.v2 1.45 17 - S.v2 (0.48*sin(t*0.48)) (t*10.21))) $ \a ->
  letExpr (S.noise2 (q / S.v2 3.1 33 - S.v2 (0.83*sin(t*0.32)) (t*6.48))) $ \b ->
    0.087*S.smoothstep 0.79 0.98 a + 0.048*S.smoothstep 0.76 0.96 b

-- One coordinate chart for the illustration. Portrait expands sky and sea,
-- ultrawide crops them, and neither stretches the sun.
expose :: TextureSlot -> TextureSlot -> TextureSlot -> TextureSlot ->
          UniformSlot -> UniformSlot -> UniformSlot -> UniformSlot -> UniformSlot -> UniformSlot -> UniformSlot -> FragmentShader
expose base near far details layout clock weather shifts first second sun = FragmentShader $
  letExpr (Uniform layout) $ \viewport ->
  letExpr (Uniform clock) $ \phase ->
  letExpr (Uniform shifts) $ \places ->
  letExpr (Uniform weather) $ \air ->
  letExpr (Uniform first) $ \a ->
  letExpr (Uniform second) $ \b ->
  letExpr (Uniform sun) $ \season ->
  letExpr (S.xy viewport + InterpolatedUV * S.v2 (S.z viewport) (S.w viewport)) $ \p ->
  letExpr (S.x p) $ \x ->
  letExpr (S.y p) $ \y ->
  letExpr (S.x phase) $ \t ->
  letExpr (S.y phase) $ \open ->
  letExpr (S.z phase) $ \wind ->
  letExpr (S.w phase) $ \night ->
  letExpr (S.x air) $ \rain ->
  letExpr (S.y air) $ \sill ->
  letExpr (S.maxE 0 (S.w viewport-900)) $ \extra ->

  letExpr (S.v2 ((x + 105*sin(0.013*t)*sin(x*0.0019634954) * (1-S.smoothstep 470 499 y))/1600) ((y + S.maxE 0 (68-y)*(0.46*extra)/(68+0.46*extra)
                  - S.maxE 0 (y-650)*(0.54*extra)/(250+0.54*extra)) / 900)) $ \uv ->
  letExpr (S.xyz (SampleAt base uv)) $ \original ->
  letExpr (S.x season) $ \alt ->
  letExpr (S.smoothstep 0.20 0.79 alt) $ \day ->
  letExpr (800 + 299*S.y season) $ \sx ->
  letExpr (455 - 315*abs alt) $ \sy ->
  letExpr (S.smoothstep 0.085 0.23 (abs alt)) $ \gleam ->
  letExpr (S.maxE 0 (y-499)) $ \h ->
  letExpr (S.v2 (x/(15+h*0.052)) (h/(1.15+0.005*h))) $ \q ->
  letExpr (S.noise2 (q + S.v2 (8*sin(t*0.08)) (6*cos(t*0.13)))) $ \crest ->
  letExpr (S.noise2 (S.scale 1.9 q + S.v2 (8*cos(t*0.07)) (10*sin(t*0.111)))) $ \riffle ->
  letExpr (crest+riffle-1) $ \ripple ->
  letExpr (S.branch (Compare Greater y 499)
    (water p original crest riffle wind night day rain sx)
    (firmament p original sx sy night day rain gleam)) $ \world ->
  letExpr (S.v2 ((x-S.x places)/0.60) ((y-215)/0.58226)) $ \town ->
  letExpr (paint details (town/S.v2 1700 1040) (S.v2 (1220/1700) (620/1040)) 0.94 world) $ \hamlet ->
  letExpr (S.mix hamlet (hamlet*S.v3 0.31 0.51 0.74) (night*S.saturate (12*luma (abs (hamlet-world))))) $ \village ->
  letExpr (bank near details a p ripple night rain day village) $ \island ->
  letExpr (bank far details b p ripple night rain day island) $ \coast ->
  letExpr ((p-S.v2 (S.y places) (S.z places))/0.73 + S.v2 180 675) $ \boat ->
  letExpr (paint details (boat/S.v2 1700 1040) (S.v2 (1220/1700) (720/1040))
           (S.smoothstep 628 635 (S.y boat) * (1-S.smoothstep 415 500 (S.x boat))) coast) $ \ferry ->
  letExpr (S.mix ferry (ferry*S.v3 0.53 0.69 0.84) (night*S.saturate (15*luma (abs (ferry-coast))))) $ \coloured ->
  letExpr (y-sill) $ \z ->
  letExpr (abs (S.fract ((x-S.w places+750)/1500)-0.5)*1500) $ \pole ->
  letExpr ((1-S.smoothstep 7 9 pole) * S.smoothstep 687 690 z) $ \posts ->
  letExpr (S.fwidth z) $ \pixel ->
  let ops = Ops S.saturate S.fract (\m n -> S.choose (Compare Less m n))
      wire = Optics.line ops 2.46 pixel (z-748) + Optics.line ops 1.54 pixel (z-773)
  in letExpr (S.maxE posts wire) $ \fence ->
  letExpr (S.mix coloured (S.v3 0.068 0.155 0.17) (open*fence)) $ \rails ->
  letExpr (S.fract ((x-S.z air+2.8*wind*sin(t*1.42+x*0.012))/1660)*1660) $ \u ->
  letExpr (S.v2 u (z+120)/S.v2 1700 1040) $ \field ->
  letExpr (SampleAt details (S.saturate field)) $ \leaf ->
  letExpr (S.branch (Compare Less u 40)
    (S.mix (SampleAt details (S.saturate (field+S.v2 (1660/1700) 0))) leaf (S.smoothstep 0 40 u)) leaf) $ \grasses ->
  letExpr (S.mix rails (S.xyz grasses) (S.w grasses*open*S.smoothstep 600 604 z)) $ \straw ->
  letExpr (S.mix straw (straw*S.v3 0.35 0.53 0.78) (night*S.smoothstep 696 808 z)) $ \rim ->
  letExpr (S.mix rim (S.v3 0.058 0.127 0.142) (open*S.smoothstep 877 879 z)) $ \window ->
  letExpr (S.dot window (S.v3 0.26 0.61 0.13)) $ \tone ->
  letExpr (S.noise2 (S.xy FragmentCoordinates * 0.83)) $ \tooth ->
  let paper = S.scale 0.89 window + S.splat (0.054*tone) + S.v3 0.031 0.044 0.05
      illumination = S.mix (S.scale (1-0.21*night) paper) window open
      drops = S.branch (Compare Greater rain 0.001) (drizzle p (S.w season)) 0
      shade = S.smoothstep 0.69 1 (S.y InterpolatedUV)
      grain = (tooth-0.5)*0.030
      baseShade = 1 - shade * (0.09*(1-open) + 0.38*S.w air)
  in S.rgba (S.scale baseShade illumination + S.splat (grain + open*rain*drops)) 1
