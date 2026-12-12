{-# LANGUAGE DataKinds #-}

-- | Light belongs to the world, not to the menu. A single Vulkan pass
-- interprets the same plates on paper and through an open window.
module Stillroom.Light (expose) where

import GameIO.Graphics (Vec2, Vec3)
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

-- A reflection breaks into many short horizontal strokes. The small waves
-- move more slowly far away. Stops preserve their phase and their position.
water :: Ray a -> Ray a -> Point a -> Colour a -> Ray a -> Ray a -> Colour a
water t wind p pigment opening rain =
  letExpr (S.y p - 499) $ \h ->
  letExpr (S.saturate (h / 402)) $ \depth ->
  letExpr ((S.x p - 1087) / (52 + depth * 112)) $ \cross ->
  letExpr (S.v2 (S.x p / (16 + depth * 23)) (h / (1.25 + 0.006*h))) $ \q ->
  letExpr (S.noise2 (q + S.v2 (t*0.64) (t*(-0.78)))) $ \crest ->
  letExpr (S.noise2 (S.scale 1.9 q + S.v2 (t*(-0.56)) (t*1.11))) $ \riffle ->
  letExpr (exp (negate (cross*cross) * 0.89)) $ \pillar ->
  letExpr (S.smoothstep 0.67 0.83 (crest*0.6 + riffle*0.4 + 0.16*pillar + wind*0.077)) $ \glints ->
  let shade = (crest + riffle - 1) * (0.068+rain*0.04)
      shaft = glints * (0.068 + 0.52*pillar) * (1-depth*0.42)
      glitter = S.scale (shaft+shade) (S.v3 1 0.92 0.68)
  in pigment + S.scale (opening * S.smoothstep 0 5 h) glitter

-- Lighthouse lenses and lit windows come from local coordinates on the
-- coast. The glow therefore stays in the lamp even while the coast moves.
dusk :: Point a -> Point a -> Point a -> Colour a -> Ray a -> Ray a -> Colour a
dusk p headland village rgb night rain =
  letExpr (S.dot rgb (S.v3 0.26 0.61 0.13)) $ \luma ->
  letExpr (S.saturate ((luma - 0.11) * 1.13)) $ \v ->
  letExpr (S.x p - 1087) $ \x ->
  letExpr (S.y p - 377) $ \y ->
  letExpr (S.norm (S.v2 x y)) $ \radius ->
  letExpr (S.x headland - 923) $ \lx ->
  letExpr (S.y headland - 345) $ \ly ->
  letExpr (S.noise2 (S.v2 (S.x village*0.23) (S.y village*0.32))) $ \shutters ->
  letExpr (S.mix (S.v3 0.034 0.077 0.153) (S.v3 0.31 0.47 0.70) (v*v*v)) $ \indigo ->
  letExpr (S.v3 0.082 0.16 0.202 + S.scale v (S.v3 0.67 0.69 0.668)) $ \fog ->
  let clear = S.mix rgb (S.mix fog rgb 0.12) (rain*0.88)
      lunar = S.scale (S.smoothstep 0.76 1 luma * (1-S.smoothstep 38 42 radius) * 0.80) (S.v3 0.95 0.94 0.78)
      beam = S.scale (spot lx ly 4.2 + 0.49*spot lx ly 28) (S.v3 1 0.67 0.24)
      lit = S.smoothstep 0.69 0.86 shutters * S.smoothstep 0.37 0.63 luma *
            (1-S.smoothstep 9 13 (abs (S.y village-547))) *
            S.smoothstep 74 120 (S.x village) * (1-S.smoothstep 1090 1110 (S.x village)) *
            S.smoothstep 0.05 0.32 (S.x headland-1280 + 2000*(1-S.smoothstep (-60) 0 (S.x headland)))
      windows = S.scale lit (S.v3 0.79 0.48 0.19)
      stars = S.smoothstep 0.942 0.998 (S.noise2 (S.scale 0.32 p)) * (1-S.smoothstep 40 305 (S.y p))
      moon = indigo + S.scale 0.059 rgb + lunar + S.splat (0.66*stars)
  in S.mix clear moon night + S.scale (night + 0.27*rain) (beam+windows)

-- Soft tracks of water on the glass are slower than the rain beyond it.
drizzle :: Point a -> Ray a -> Ray a
drizzle p t =
  letExpr (S.v2 (S.x p - 0.29*S.y p) (S.y p)) $ \q ->
  letExpr (S.noise2 (q / S.v2 1.45 17 - S.v2 0 (t*10.21))) $ \a ->
  letExpr (S.noise2 (q / S.v2 3.1 33 - S.v2 0 (t*6.48))) $ \b ->
    0.087*S.smoothstep 0.79 0.98 a + 0.048*S.smoothstep 0.76 0.96 b

-- One coordinate chart for the illustration. Portrait expands sky and sea,
-- ultrawide crops them, and neither stretches the sun.
expose :: TextureSlot -> TextureSlot -> TextureSlot -> TextureSlot ->
          UniformSlot -> UniformSlot -> UniformSlot -> UniformSlot -> FragmentShader
expose base cape village reeds layout clock shifts weather = FragmentShader $
  letExpr (Uniform layout) $ \viewport ->
  letExpr (Uniform clock) $ \phase ->
  letExpr (Uniform shifts) $ \places ->
  letExpr (Uniform weather) $ \air ->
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

  letExpr (S.v2 (x/1600) ((y + S.maxE 0 (68-y)*(0.46*extra)/(68+0.46*extra)
                  - S.maxE 0 (y-650)*(0.54*extra)/(250+0.54*extra)) / 900)) $ \uv ->
  letExpr (S.xyz (SampleAt base uv)) $ \original ->
  letExpr (S.branch (Compare Greater y 499) (water t wind p original open rain) original) $ \tide ->
  letExpr (S.v2 (x-S.x places) y) $ \headland ->
  letExpr (S.v2 ((x-S.y places)/0.6) ((y-214)/0.58226)) $ \town ->
  letExpr ((p - S.v2 (S.z places) 533) / 0.72 + S.v2 180 675) $ \boat ->
  letExpr (paint village (boat / S.v2 1220 720) 1
           (S.smoothstep 627 633 (S.y boat)) tide) $ \ferry ->
  letExpr (paint village (town / S.v2 1220 720) (S.v2 1 (620/720)) 1 ferry) $ \far ->
  letExpr (paint cape (headland / S.v2 1300 720) 1 1 far) $ \coast ->
  letExpr (dusk p headland town coast night rain) $ \coloured ->
  letExpr (y-sill) $ \z ->
  letExpr (abs (S.fract ((x-S.w places+750)/1500)-0.5)*1500) $ \pole ->
  letExpr ((1-S.smoothstep 7 9 pole) * S.smoothstep 687 690 z) $ \posts ->
  letExpr (S.minE (abs (z-748)) (abs (z-773)*1.6)) $ \distanceToWire ->
  letExpr (S.maxE posts (1-S.smoothstep 0.64 2.1 distanceToWire)) $ \fence ->
  letExpr (S.mix coloured (S.v3 0.068 0.155 0.17) (open*fence)) $ \rails ->
  letExpr (S.v2 (S.fract ((x - S.z air + 2.8*wind*sin(t*1.42 + x*0.012))/1660) * (1660/1700))
                ((z-600)/320)) $ \field ->
  letExpr (paint reeds field 1 open rails) $ \straw ->
  letExpr (S.mix straw (straw*S.v3 0.35 0.53 0.78) (night*S.smoothstep 696 808 z)) $ \rim ->
  letExpr (S.mix rim (S.v3 0.058 0.127 0.142) (open*S.smoothstep 877 879 z)) $ \window ->
  letExpr (S.dot window (S.v3 0.26 0.61 0.13)) $ \tone ->
  letExpr (S.noise2 (S.xy FragmentCoordinates * 0.83)) $ \tooth ->
  let paper = S.scale 0.74 window + S.splat (0.128*tone) + S.v3 0.089 0.112 0.106
      illumination = S.mix (S.scale (1-0.21*night) paper) window open
      drops = S.branch (Compare Greater rain 0.001) (drizzle p t) 0
      shade = S.smoothstep 0.69 1 (S.y InterpolatedUV)
      grain = (tooth-0.5)*0.047
      baseShade = 1 - shade * (0.17*(1-open) + 0.38*S.w air)
  in S.rgba (S.scale baseShade illumination + S.splat (grain + open*rain*drops)) 1
