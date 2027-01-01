-- | 灯りを返す / The Answering Window
--
-- A page holds two statements of four bars. The first pair of pages in
-- each chapter shares an idea, as do the last pair. Their bar lines
-- move. Looking up a note never requires playing from page zero.
module Stillroom.Score.Writing
  ( Part (..), Note (..), sampleRate, notes, page
  ) where

import Data.Bits (popCount, shiftR, xor)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word64)

sampleRate :: Int
sampleRate = 48000

data Part = Song | Whisper | Bass | Inside | Answer | Strings | Drops
  deriving (Eq, Show)

-- Absolute frame, hand, MIDI key, frames before damping, strength.
data Note = Note !Integer !Part !Int !Int !Float
  deriving (Eq, Show)

-- One draw per musical choice. Editing a bass figure needn't shift all
-- the melodic decisions that follow it.
draw :: Integer -> Int -> Word64
draw n salt = xor y (shiftR y 31)
  where
    w = (fromInteger n + 1) * 0x9e3779b97f4a7c15 + fromIntegral salt * 0x632be59bd9b4e019
    x = xor w (shiftR w 30) * 0xbf58476d1ce4e5b9
    y = xor x (shiftR x 27) * 0x94d049bb133111eb

choose :: Integer -> Int -> NonEmpty a -> a
choose n salt (a :| as) = case drop index (a : as) of
  x : _ -> x
  [] -> a
  where index = fromIntegral (mod (draw n salt) (fromIntegral (length as + 1)))

sway :: Integer -> Int -> Double
sway n salt = fromIntegral (mod (draw n salt) 20001) / 10000 - 1

-- At a chapter boundary exactly one bit of the Gray code changes.
-- Consequently the two keys are neighbours on the circle of fifths.
tonic :: Integer -> Int
tonic chapter = 58 + mod (3 + 7 * steps) 12
  where
    mask = 0xa69d :: Integer
    steps = popCount (xor mask (xor chapter (shiftR chapter 1))) - popCount mask

-- Scale degrees relative to the tonic above. Negative degrees are used
-- by the left hand, e.g. -7 is the tonic an octave down.
pitch :: Int -> Int -> Int
pitch home d = home + 12 * octave + 2 * step - if step >= 3 then 1 else 0
  where (octave, step) = divMod d 7

data Chord = Chord !Int !Int -- root, sounding bass

harmony :: Integer -> Int -> Chord
harmony p bar
  | p == 0 = case bar of
      0 -> four
      1 -> first
      2 -> two
      3 -> five
      4 -> six
      5 -> four
      6 -> five
      _ -> one
  | otherwise = case bar of
      0 -> roll (four :| [six, one, four, two])
      1 -> case root 0 of
        5 -> roll (three :| [four, first])
        0 -> roll (fiveOverTwo :| [three, six])
        _ -> roll (first :| [six, one, three])
      2 -> if root 1 == 5 then roll (four :| [two]) else roll (two :| [four, six])
      3 -> if root 2 == 5 then roll (three :| [four]) else roll (five :| [five, first])
      4 -> if root 3 == 4 then roll (six :| [one, six]) else roll (four :| [two, six])
      5 -> if root 4 == 5 then roll (four :| [three, two]) else roll (first :| [two, four])
      6 -> if root 5 == 2 then roll (four :| [six, five]) else roll (five :| [five, four])
      _ | mod p 6 == 5 -> one
        | otherwise -> roll (one :| [one, six, first])
  where
    roll = choose p (100 + bar)
    root b = case harmony p b of Chord r _ -> r
    one = Chord 0 0
    first = Chord 0 2
    two = Chord 1 1
    three = Chord 2 2
    four = Chord 3 3
    five = Chord 4 4
    fiveOverTwo = Chord 4 1
    six = Chord 5 5

-- The leap and the two small steps back are the signature. The same
-- four pitches float above a different bass during the answer.
type Figure = [(Double, Int, Double, Float)]

opening :: Int -> Figure
opening line = case line of
  0 -> [(0.17,2,0.81,0.81), (1.02,7,1.29,1.03), (2.45,6,0.54,0.75),
        (3.13,5,0.68,0.79), (4.23,4,1.93,0.95), (6.54,2,0.76,0.66)]
  1 -> [(0.09,1,0.93,0.79), (1.03,5,1.31,0.94), (2.52,4,0.54,0.73),
        (3.16,3,0.64,0.78), (4.31,1,2.03,0.83)]
  2 -> [(0.18,2,0.84,0.76), (1.06,7,1.41,1.00), (2.53,6,0.55,0.82),
        (3.18,5,0.73,0.85), (4.17,4,1.08,0.79), (5.58,5,0.57,0.81),
        (6.25,7,1.68,0.94)]
  _ -> [(0.42,6,0.54,0.83), (1.12,4,0.74,0.75), (2.04,1,1.55,0.77),
        (4.21,0,2.72,0.87)]

-- A pair of bars: sing toward a chord tone, borrow a neighbour, then
-- choose the landing from the NEXT chord. Keep the turn recognisable
-- when the middle of the phrase is turned upside down or stretched.
sing :: Integer -> Int -> Figure
sing 0 line = opening line
sing p line
  | quiet && line == 1 = []
  | quiet && line == 3 = [(0.20, top, 2.3, 0.74), (4.08, end, 2.4, 0.72)]
  | mod p 18 == 12 && line == 0 = opening 0
  | otherwise = lead ++ turn ++ settle ++ after
  where
    pair = p - mod p 2
    quiet = mod p 6 == 5
    home = tonic (div p 6)
    Chord root _ = harmony p (2*line)
    Chord next _ = harmony p (2*line + 1)
    pick salt = choose pair (200 + salt)
    local salt = choose p (260 + 10*line + salt)
    high = mod p 6 == 3
    centre = div ((70 - home) * 7) 12 + pick 0 (0 :| [0, -1, 1])
    contour = case line of
      0 -> 0
      1 -> pick 1 (-1 :| [-2, 1, 2])
      2 -> if high then 3 else pick 2 (0 :| [0, 2, 1])
      _ -> -2
    match r t = case mod (t-r) 7 of
      1 -> t+1
      3 -> t-1
      5 -> t-1
      _ -> t
    top = match root (centre + contour + if high then 2 else 1)
    leap = pick 3 (5 :| [5, 4, 3, 2])
    low = max (centre-4) (top - if odd line then max 2 (leap-1) else leap)
    step = if line == 1 && pick 4 (True :| [False]) then 1 else -1
    end | line == 3 && quiet = match next (centre-3)
        | otherwise = match next (max (centre-3) (min (centre+3) landing))
    landing = top + step * local 0 (3 :| [2, 4, 3])
    linger = pick 5 (0 :| [0.20, 0.45, 0.80])
    shape = pick 6 (0 :| [1, 2, 3, 0, 4] :: NonEmpty Int)
    lead
      | quiet = [(0.44,low,1.48,0.72), (2.12,top,1.90,0.88)]
      | shape == 1 = [(0.17,top,1.56,0.95), (1.91,low,0.41,0.71)]
      | shape == 2 = [(0.16,low,0.37,0.75), (0.61,low+1,0.68,0.80),
                       (1.44,top,1.18,1.00)]
      | shape == 3 = [(0.34,low,1.45,0.78), (2.04,top,1.21,0.98)]
      | otherwise = [(0.12+linger,low,0.86,0.76), (1.05+linger,top,1.2,1.00)]
    turn
      | quiet = []
      | shape == 3 || shape == 4 = [(3.46,top+step,0.46,0.75)]
      | otherwise = [(2.73, top+step, 0.51, 0.83), (3.40, top+2*step, 0.58, 0.78)]
    settle = [(4.19 + linger/3, end, 1.82, 0.91)]
    after
      | quiet || line == 3 = []
      | high && odd line = [(6.37,end-1,0.48,0.59), (6.97,end,0.72,0.76)]
      | local 2 (True :| [False, False]) = [(6.72,match next (max (centre-3) (end-2)),0.71,0.71)]
      | otherwise = []

-- The middle voice can enter on either side of the strong note and,
-- sometimes, finish the sentence on its own.
leftHand :: Integer -> Int -> [(Part, Figure)]
leftHand p bar
  | silence = []
  | otherwise = [(Bass, bottom), (Inside, middle), (Answer, reply),
                 (Strings, bow), (Drops, glint)]
  where
    Chord r bass = harmony p bar
    choice salt = choose p (400 + bar*10 + salt)
    section = mod p 6
    bare = section == 5 || section == 2
    silence = (bar == 7 && bare) || (bar == 3 && section == 5)
    start = choice 0 (0.04 :| [0.06, 0.08, 0.14])
    fifth = r + 4 - 14
    third = r + 2 - 7
    root = r - 7
    colour = if r == 4 then r + 1 - 7 else r + 6 - 7
    bottom = [(start, bass-14, 2.67, 0.83)]
    middle
      | not (null reply) = [(0.76,fifth,1.45,0.63)]
      | bare && even bar = [(1.62,third,2.18,0.66)]
      | bar == 7 = [(0.82,fifth,2.33,0.57), (1.37,third,2.15,0.51)]
      | otherwise = case choice 1 (0 :| [1, 2, 3, 4] :: NonEmpty Int) of
          0 -> [(0.69,fifth,1.55,0.66), (1.51,third,1.71,0.78)]
          1 -> [(1.29,root,1.37,0.72), (1.82,third,1.76,0.67)]
          2 -> [(0.67,fifth,1.78,0.65), (1.81,root,1.66,0.75), (2.18,third,1.16,0.70)]
          3 -> [(1.64,third,1.93,0.72)]
          _ -> [(0.61,root,1.51,0.71), (1.72,colour,1.08,0.62)]
    reply
      | even bar || bar == 7 = []
      | bare || choice 2 (True :| [True, False]) = choice 3 $
          [(1.83,third,0.63,0.70), (2.61,colour,0.61,0.79), (3.28,r+4-7,0.57,0.66)] :|
          [[(1.66,root,0.69,0.67), (2.39,r+4-7,1.15,0.78)],
           [(1.38,third,1.04,0.73), (2.91,root,0.85,0.64)]]
      | otherwise = []
    bow
      | bar == 7 || (even bar && section /= 3) = []
      | otherwise = [(0.07,if odd bar then root else third,3.3,0.87)]
    glint
      | bar == 7 || bare || even bar = []
      | otherwise = [(1.60, r+7,1.72,0.80), (2.23, r+4,1.84,0.64)]

nominal :: Integer
nominal = 32 * toInteger sampleRate

boundary :: Integer -> Integer
boundary 0 = 0
boundary p = p * nominal + round (1.85 * fromIntegral sampleRate * sway p 501)

-- Timing and touch depend on the written gesture, never the size or order
-- of output buffers. Floating-point time stays local to one page.
page :: Integer -> [Note]
page p
  | p < 0 = []
  | otherwise = concatMap duet [0..3]
  where
    origin = boundary p
    seconds = fromIntegral (boundary (p+1) - origin) / fromIntegral sampleRate
    home = tonic (div p 6)
    section = mod p 6
    singing = if section == 2 || section == 5 then Whisper else Song
    swell = case section of
      2 -> 0.84
      3 -> 1.03
      5 -> 0.78
      _ -> 0.96
    tempo t = seconds * t / 32 + 0.120 * sin (pi*t/4) + 0.095 * sin (pi*t/8)
    play part offset (t, degree, gate, level) =
      let beat = offset + t
          salt = 1000 + round (beat * 370)
          at = origin + round (fromIntegral sampleRate * (tempo beat + 0.027 * sway p salt))
          hold = round (fromIntegral sampleRate * (tempo (beat+gate) - tempo beat))
          strength = level * swell * realToFrac (1 + 0.056 * sway p (salt+1))
          midi = pitch home degree
          key = case part of
            Bass -> if midi < 34 then midi + 12 else midi
            Drops -> min 86 midi
            _ -> max 34 (min 83 midi)
      in Note at part key hold strength
    duet line = map (play singing offset) melody ++
      [play part (offset+delay) event
      | b <- [0,1], let delay = 4 * fromIntegral b
      , (part, figure) <- leftHand p (2*line+b), event <- figure
      , part /= Inside && part /= Answer || not (any (crowds delay event) melody)]
      where
        offset = 8 * fromIntegral line
        melody = sing p line
        -- Give a close unison or a rubbing semitone to the singer alone.
        crowds delay (a,da,_,_) (b,db,_,_) =
          abs (a+delay-b) < 0.69 && abs (pitch home da - pitch home db) <= 1

-- Include attacks up to eight seconds back for the slowest transposition
-- of a six-second key. A boundary can drift by at most 1.85 seconds.
notes :: Integer -> Int -> [Note]
notes start count =
  [note | p <- [max 0 (div start nominal - 1) .. div finish nominal + 1]
        , boundary p < finish
        , boundary (p+1) > earliest
        , note@(Note at _ _ _ _) <- page p
        , at >= earliest, at < finish]
  where
    earliest = start - toInteger (8 * sampleRate)
    finish = start + toInteger count
