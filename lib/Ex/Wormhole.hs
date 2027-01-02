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
ground =
  phrase peak "c2@6 [c2,cs2]@5 [c2,cs2,ef2]@5 [b1,c2,d2,ef2]@5 [bf1,c2,cs2,ef2,e2]@5"
    <> phrase (breaking - peak) "[a1,bf1,c2,cs2,ef2,e2]"
    <> phrase (end - breaking) "[a1,bf1,c2]"

-- | The same an octave up, for speakers that cannot reach down there.
upperGround :: Horizontal [Note 12]
upperGround =
  phrase peak "~@6 [c3,cs3]@5 [c3,cs3,ef3]@5 [b2,c3,d3]@5 [bf2,c3,cs3,ef3]@5"
    <> phrase (breaking - peak) "[a2,bf2,c3,cs3,ef3]"
    <> phrase (end - breaking - 2) "[a2,bf2]"

-- | A beating of the air, slowed down until it can be felt.
throb :: Horizontal [Note 12]
throb = phrase peak "~@8 e2@6 d2@6 cs2@6" <> phrase (breaking - peak) "c2" <> phrase 5 "c2"

------------------------------------------------------------------------------
-- The drums

-- | Strokes that come closer together: at first a few in a bar and never
-- regular, by the peak too fast to tell apart. Given when they begin, two
-- notes to choose from, and a seed.
strokes :: Time -> [Note 12] -> Int -> Horizontal [Note 12]
strokes from drums seed = timeline (go from (randoms seed))
  where
    go t (a : b : more)
      | t >= breaking + 3 = []
      | otherwise =
          let gap = quantised t * ([3 / 4, 1, 1, 5 / 4] !! dice 4 a)
           in (t, gap, [drums !! dice (length drums) b]) : go (t + gap) more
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
clap :: [Note 12] -> Horizontal [Note 12]
clap ps = timeline [(t, min 3 (next - t), ps) | (t, next) <- zip claps (drop 1 claps <> [end])]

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
climb :: Time -> [Note 12] -> Horizontal [Note 12]
climb from chord' = rest from <> go from 0
  where
    go :: Time -> Note 12 -> Horizontal [Note 12]
    go t up
      | t >= peak = hit (breaking - peak) (at' up)
      | otherwise = let d = min (peak - t) (if t < 18 then 1 else 1 / 2) in hit d (at' up) <> go (t + d) (up + 1)
    at' up = fmap (+ up) chord'

climbSwell :: Time -> Double -> Envelope
climbSwell from top = envelope [(from, 0), (peak - 4, top * 0.5), (peak, top), (breaking - 1 / 8, top), (breaking, 0)]

------------------------------------------------------------------------------

-- | All of it a little below full, to leave the synth headroom at the peak.
song :: [Swelled (Horizontal [Note 12])]
song = fmap (\(Swelled e part) -> swell (scaleEnvelope 0.8 e) part)
  [ swell (gathering 0 1) ground
  , swell (gathering 6 0.7) upperGround
  , swell (gathering 8 0.85) throb
  , swell (gathering 3 0.7) (strokes 3 (spell "e2 g2 a2") 7)
  , swell (gathering 9 0.65) (strokes 9 (spell "a2 c3 d3") 42)
  , swell (gathering 14 0.6) (strokes 14 (spell "c2 d2 f2") 99)
  , swell (clapSwell 0.7) (clap (spell "c2 g2"))
  , swell (clapSwell 0.6) (clap (spell "e2"))
  , swell (gathering 4 0.75) (rest 4 <> phrase (breaking - 4) "e2" <> phrase (end - breaking) "c2")
  , swell (climbSwell 12 0.5) (climb 12 (spell "f2 c3"))
  , swell (climbSwell 14 0.5) (climb 14 (spell "b2 c3 f3"))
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
