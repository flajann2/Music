{-# LANGUAGE DataKinds #-}

-- | "Wormhole": an original piece that is one long crescendo of thunder, for
-- going through the Star Gate with the room shaking.
--
-- It begins with a hum at the edge of hearing. The sub-bass spreads from one
-- note into a cluster whose neighbouring semitones beat against each other, a
-- few times a second, which is what makes a room tremble. Single drum strokes
-- far off come closer together until they are a roar. Thunder claps, each
-- nearer than the last, do the same. Low brass and voices climb by semitones
-- all the while, and at the top everything breaks at once and rolls away.
module Ex.Wormhole
  ( song
  , piece
  , claps
  , strokes
  , peak
  , end
  ) where

import Ex.StarGate (randoms, timeline)
import Music

------------------------------------------------------------------------------
-- The shape

-- | When it breaks, how long it stays at its height, and when it is silent.
peak, breaking, end :: Time
peak = 26
breaking = peak + 3
end = 36

midi :: [Int] -> [Note 12]
midi = fmap fromMidi

-- | How far along the way to the peak a time is, from 0 to 1.
progress :: Time -> Double
progress t = max 0 (min 1 (fromRational (t / peak)))

-- | A crescendo in waves: each surge is higher than the last, and falls back
-- less. Given when a part comes in, and how loud it gets.
gathering :: Time -> Double -> Envelope
gathering from top = envelope $
  (from, if from == 0 then top * 0.35 else 0)
    : [ (t, top * level * (0.4 + 0.6 * progress t ** 1.5))
      | (t, level) <- zip [from + 2, from + 4 .. peak - 1] (cycle [1, 0.7])
      ]
    <> [(peak, top), (breaking, top), (breaking + 3 / 2, top * 0.7), (breaking + 4, top * 0.45), (end, 0)]

------------------------------------------------------------------------------
-- The ground

-- | From one note to a cluster of six, all below 50 Hz.
ground :: Horizontal [Note 12]
ground = foldMap (\(d, ps) -> hit d (midi ps))
  [ (6, [24])
  , (5, [24, 25])
  , (5, [24, 25, 27])
  , (5, [23, 24, 26, 27])
  , (5, [22, 24, 25, 27, 28])
  , (breaking - peak, [21, 22, 24, 25, 27, 28])
  , (end - breaking, [21, 22, 24])
  ]

-- | The same an octave up, for speakers that cannot reach down there.
upperGround :: Horizontal [Note 12]
upperGround = rest 6 <> foldMap (\(d, ps) -> hit d (midi ps))
  [ (5, [36, 37])
  , (5, [36, 37, 39])
  , (5, [35, 36, 38])
  , (5, [34, 36, 37, 39])
  , (breaking - peak, [33, 34, 36, 37, 39])
  , (end - breaking - 2, [33, 34])
  ]

-- | A beating of the air, slowed down until it can be felt.
throb :: Horizontal [Note 12]
throb = rest 8 <> foldMap (\(d, p) -> hit d (midi [p])) [(6, 28), (6, 26), (6, 25), (breaking - peak, 24), (5, 24)]

------------------------------------------------------------------------------
-- The drums

-- | Strokes that come closer together: at first a few in a bar and never
-- regular, by the peak too fast to tell apart. Given when they begin, two
-- notes to choose from, and a seed.
strokes :: Time -> [Int] -> Int -> Horizontal [Note 12]
strokes from drums seed = timeline (go from (randoms seed))
  where
    go t (a : b : more)
      | t >= breaking + 3 = []
      | otherwise =
          let gap = quantised t * ([3 / 4, 1, 1, 5 / 4] !! dice 4 a)
           in (t, gap, midi [drums !! dice (length drums) b]) : go (t + gap) more
    go _ _ = []
    dice k r = (r `div` 65536) `mod` k
    -- Halves, then ever smaller, and thinning out again after the break.
    quantised t
      | t > breaking = 1 / 16 + (t - breaking) / 16
      | p < 0.2 = 1 / 2
      | p < 0.4 = 1 / 4
      | p < 0.6 = 1 / 8
      | p < 0.8 = 1 / 16
      | otherwise = 1 / 32
      where p = progress t

------------------------------------------------------------------------------
-- The thunder

-- | When it claps: the gaps shrink all the way to the peak.
claps :: [Time]
claps = takeWhile (< peak) (scanl (+) 5 [4, 7 / 2, 3, 5 / 2, 2, 3 / 2, 3 / 2, 1, 1, 3 / 4, 3 / 4, 1 / 2]) <> [peak, peak + 1, peak + 2, breaking]

-- | Each clap strikes and rolls on until the next.
clap :: [Int] -> Horizontal [Note 12]
clap ps = timeline [(t, min 3 (next - t), midi ps) | (t, next) <- zip claps (drop 1 claps <> [end])]

-- | Loudest as it strikes, and rolling away. Nearer each time.
clapSwell :: Double -> Envelope
clapSwell top = envelope (concat [strike t (next - t) | (t, next) <- zip claps (drop 1 claps <> [end])])
  where
    strike t gap =
      let loud = top * (0.35 + 0.65 * progress t)
       in [(t, loud), (t + gap - 1 / 32, loud * if gap > 4 then 0 else 0.5)]

------------------------------------------------------------------------------
-- What climbs

-- | Up by a semitone at a time, faster towards the end, and held at the top.
climb :: Time -> [Int] -> Horizontal [Note 12]
climb from chord' = rest from <> go from 0
  where
    go t up
      | t >= peak = hit (breaking - peak) (at' up)
      | otherwise = let d = min (peak - t) (if t < 18 then 1 else 1 / 2) in hit d (at' up) <> go (t + d) (up + 1)
    at' up = midi (fmap (+ up) chord')

climbSwell :: Time -> Double -> Envelope
climbSwell from top = envelope [(from, 0), (peak - 4, top * 0.5), (peak, top), (breaking - 1 / 8, top), (breaking, 0)]

------------------------------------------------------------------------------

-- | All of it a little below full, to leave the synth headroom at the peak.
song :: [Swelled (Horizontal [Note 12])]
song = fmap (\(Swelled e part) -> swell (scaleEnvelope 0.8 e) part)
  [ swell (gathering 0 1) ground
  , swell (gathering 6 0.7) upperGround
  , swell (gathering 8 0.85) throb
  , swell (gathering 3 0.7) (strokes 3 [28, 31, 33] 7)
  , swell (gathering 9 0.65) (strokes 9 [33, 36, 38] 42)
  , swell (gathering 14 0.6) (strokes 14 [24, 26, 29] 99)
  , swell (clapSwell 0.7) (clap [24, 31])
  , swell (clapSwell 0.6) (clap [28])
  , swell (gathering 4 0.75) (rest 4 <> hit (breaking - 4) (midi [28]) <> hit (end - breaking) (midi [24]))
  , swell (climbSwell 12 0.5) (climb 12 [29, 36])
  , swell (climbSwell 14 0.5) (climb 14 [35, 36, 41])
  ]

piece :: Piece
piece =
  Piece
    { pieceName = "wormhole"
    , pieceDescription = "Original crescendo of thunder: sub-bass, drums closing into a roar, as if through the Star Gate"
    , pieceTempo = 60
    , piecePrograms =
        [ 19 -- church organ
        , 43 -- contrabass
        , 125 -- helicopter, far below its pitch
        , 116 -- taiko
        , 47 -- timpani
        , 118 -- synth drum
        , 116 -- taiko, for the claps
        , 127 -- gunshot, slowed to thunder
        , 122 -- seashore, as a roar
        , 57 -- trombones
        , 52 -- choir
        ]
    , pieceVelocity = 112
    , pieceReverb = 120
    , pieceMusic = song
    }
