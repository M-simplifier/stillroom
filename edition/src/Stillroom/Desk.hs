-- | One description of the controls drives lettering, hit testing and hints.
module Stillroom.Desk
  ( Type, withType, Command(..), Point, Desk(..), select, typeset
  , titles, characters, trackTitle, levelAt
  ) where

import Data.ByteString qualified as BS
import Data.List (find)
import GameIO.Graphics
import GameIO.Text qualified as Text
import GameIO.Text.Atlas qualified as Atlas
import GameIO.Text.Render qualified as Ink
import Stillroom.Route (Chapter, chapterName)

type Point = (Int,Int)
type Type = Ink.AtlasTexture

data Command = Travel | Sound | Next | Light | Full | Volume Int deriving (Eq,Show)
data Desk = Desk
  { mouse :: !(Maybe Point)
  , gain :: !Int
  , silent :: !Bool
  , available :: !Bool
  , track :: !Int
  , chapter :: !Chapter
  , strength :: !Float
  }

titles :: [String]
titles = ["水のひかり","橋の下で","白いシャツの午後","夜の渡し","海の見える席"]

trackTitle :: Int -> String
trackTitle i = case drop i titles of
  t:_ -> t
  _ -> "海の見える席"

characters :: String
characters = concat titles ++ concatMap chapterName [minBound..maxBound] ++
  "STILLROOM 0123456789.%・窓をひらく音を消す聴次の曲全画面景色替えるが使えません"

withType :: Renderer -> FilePath -> (Type -> IO a) -> IO a
withType renderer path use = do
  font <- either (fail . show) pure . Text.decodeFontFace 0 =<< BS.readFile path
  px <- maybe (fail "invalid type size") pure (Text.pixelSize 44)
  atlas <- either (fail . show) pure (Atlas.buildAtlas 1024 font px characters)
  Ink.withAtlasTexture renderer atlas use

data Region = Region Command Float Float Float Float

-- All controls are in device pixels, with a common baseline. Avoid hidden
-- click targets when the palette is gone.
palette :: Point -> (Float,Float,Float,[Region])
palette (w,h) = (s,left,b,buttons)
  where
    wide = fromIntegral w
    tall = fromIntegral h
    s = min (wide / 750) (max 0.79 (min 2 (min (wide/1230) (tall/680))))
    left = wide * 0.047
    right = wide - left
    b = tall - max (53*s) (0.092*tall)
    area cmd x len = Region cmd (right-x*s) b (len*s) (48*s)
    buttons =
      [ area Travel 80 160, area Full 200 48, area Next 258 48
      , area Sound 422 44, area (Volume 0) 341 102
      , Region Light (left + 82*s) (b-2*s) (167*s) (66*s) ]

inside :: Point -> Region -> Bool
inside (px,py) (Region _ x y w h) = abs (fromIntegral px-x) <= w/2 && abs (fromIntegral py-y) <= h/2

select :: Point -> Point -> Command
select size point@(px,_) =
  case find (inside point) regions of
    Nothing -> Travel
    Just (Region (Volume _) _ _ _ _) -> Volume (levelAt size px)
    Just (Region cmd _ _ _ _) -> cmd
  where (_,_,_,regions) = palette size

levelAt :: Point -> Int -> Int
levelAt size px = max 0 (min 100 (round ((fromIntegral px-x)*100/(90*s) + 50)))
  where (s,l,_,_) = palette size
        x = fromIntegral (fst size) - l - 341*s

-- The same small vocabulary draws the transport and the hover border.
type Pen = [(Float,Float)]

edge :: Float -> PointF -> PointF -> Pen
edge thickness (x,y) (u,v) =
  [(x-a,y+b),(u-a,v+b),(x+a,y-b),(u-a,v+b),(u+a,v-b),(x+a,y-b)]
  where
    k = thickness / (2*max 0.001 (sqrt ((x-u)*(x-u)+(y-v)*(y-v))))
    a = (v-y)*k
    b = (u-x)*k

type PointF = (Float,Float)

stroke :: Float -> Pen -> Pen
stroke k ps = concat (zipWith (edge k) ps (drop 1 ps))

circle :: Float -> Float -> Float -> Pen
circle x y r = [(x+r*cos a,y+r*sin a) | i <- [0..32::Int], let a=fromIntegral i*pi/16]

dot :: Float -> Float -> Float -> Pen
dot x y r = concat (zipWith (\a b -> [(x,y),a,b]) arc (drop 1 arc))
  where arc = circle x y r

icon :: Command -> Desk -> Pen
icon Travel _ = stroke 1.5 [(40,0),(57,0)] ++ stroke 1.5 [(51,-6),(57,0),(51,6)] ++ stroke 1.1 rim
  where
    semi x a = [(x+22*cos t,22*sin t) | i <- [0..32::Int], let t=a+fromIntegral i*pi/32]
    rim = semi 56 (-pi/2) ++ semi (-56) (pi/2) ++ [(56,-22)]
icon Sound d = stroke 1.7 [(-10,-3),(-6,-3),(-1,-8),(-1,8),(-6,3),(-10,3),(-10,-3)] ++
  if silent d || gain d == 0 || not (available d)
  then stroke 1.6 [(3,-3),(10,4)] ++ stroke 1.6 [(10,-3),(3,4)]
  else concat [stroke 1.55 [(r*cos a,r*sin a) | i <- [-5..5::Int], let a=fromIntegral i*0.15] | r <- [5,10]]
icon Next _ = stroke 1.6 [(-7,-8),(5,0),(-7,8),(-7,-8)] ++ stroke 1.8 [(8,-8),(8,8)]
icon Full _ = concat [stroke 1.55 [(a*3,b*8),(a*10,b*8),(a*10,b*2)] | a <- [-1,1], b <- [-1,1]]
icon Light _ = stroke 1.4 [(12,3),(16,7),(20,3)]
icon _ _ = []

typeset :: Type -> Point -> Desk -> [OverlayBatch]
typeset font size desk
  | strength desk <= 0 = []
  | otherwise = brand ++ concatMap render controls
  where
    (s,left,b,controls) = palette size
    white a = Color 1 0.985 0.90 (strength desk * a)
    ink value x y points = OverlayBatch Nothing
      [Vertex (x+dx*s) (y+dy*s) 0 0 0 (white value) | (dx,dy) <- points]
    text a x y height spacing label =
      case Ink.atlasTextBatch font (realToFrac x) (realToFrac y)
               (realToFrac (height*s)/44) (spacing*44/realToFrac height) (white a) label of
        Left _ -> []
        Right (_,batch) -> [batch]
    hot region = maybe False (\p -> inside p region) (mouse desk)
    near cmd = any (\r@(Region action _ _ _ _) -> cmd==action && hot r) controls
    brand = text 0.92 left (b-11*s) 10.5 3.8 "STILLROOM" ++
            text 1 left (b+21*s) 22 4 (chapterName (chapter desk)) ++
            [ink 0.9 (left + s*fromIntegral (length (chapterName (chapter desk))*26)) (b+7*s) (icon Light desk)] ++
            text 0.94 (left+166*s) (b+17*s) 13 1
              (if near Light then "景色を替える" else "")
    render region@(Region action x y _ _) =
      let bright = if hot region then 1 else 0.88
          note t = text 1 (x-19*s) (y-35*s) 12 0.9 t
      in case action of
        Travel -> ink bright x y (icon Travel desk) :
                  text 1 (x-50*s) (y+5*s) 14.6 1.55 "窓をひらく"
        Light -> []
        Volume _ ->
          let level = if silent desk || not (available desk) then 0 else fromIntegral (gain desk)/100
              end = 90*level - 45
              label | not (available desk) = "音が使えません"
                    | hot region = show (gain desk) ++ "%"
                    | near Sound = if silent desk || gain desk == 0 then "音を聴く" else "音を消す"
                    | otherwise = trackTitle (track desk)
          in [ink 0.46 x y (edge 1.2 (-45,0) (45,0)),ink 0.98 x y (edge 1.8 (-45,0) (end,0) ++ dot end 0 3.7)] ++
             text 0.91 (x-45*s) (y-21*s) 11.8 1.25 label
        _ -> [ink bright x y (icon action desk)] ++
             (if not (hot region) then [] else case action of
               Full -> note "全画面"
               Next -> note "次の曲"
               _ -> [])
