{-# LANGUAGE DataKinds #-}

-- | "Star Gate": an original sound-mass piece in the micropolyphonic
-- style heard in the Star Gate sequence of /2001/. It is not Ligeti's
-- music, only the same kind of texture.
--
-- Twelve voices share a band of chromatic pitch. Each voice holds a fixed
-- place in the band (lowest voice at the bottom) and re-reads its pitch on
-- its own slow, out-of-phase cycle, so as the band's centre and width
-- drift, the voices creep by semitones at different moments. The result
-- is a shimmering cluster rather than chords. The band blooms from a
-- single pitch, narrows to a high corridor, sinks dark and wide, and
-- dissolves upward.
--
-- Underneath, a rumble layer: sub-bass organ clusters whose neighbouring
-- semitones beat against each other, irregular timpani rolls that never
-- settle into a pulse, and a sea-wash pitched far down. Everything swells
-- and recedes with MIDI expression (see "Music.Dynamics").
module Ex.StarGate
  ( song
  , piece
  , band
  , timeline
  , randoms
  ) where

import Music

------------------------------------------------------------------------------
-- The shimmering band

voices :: Int
voices = 12

-- | The band over time, as (time, centre, width) keyframes in semitones
-- around middle C, eased smoothly between.
keyframes :: [(Time, Double, Double)]
keyframes =
  [ (0, 0, 1) -- one pitch
  , (6, -2, 40) -- bloom across three octaves
  , (12, 0, 44)
  , (18, 14, 10) -- rising, narrowing
  , (24, 20, 4) -- the corridor: a tight high cluster
  , (28, 6, 20)
  , (32, -14, 30) -- dark and low
  , (38, 4, 36)
  , (44, 24, 6) -- dissolve upward
  ]

end :: Time
end = 44

-- | Centre and width of the band at a time.
band :: Time -> (Double, Double)
band t = go keyframes
  where
    go ((t0, c0, w0) : later@((t1, c1, w1) : _))
      | t <= t1 =
          let x = fromRational ((t - t0) / (t1 - t0))
              s = x * x * (3 - 2 * x) -- smoothstep
           in (c0 + (c1 - c0) * s, w0 + (w1 - w0) * s)
      | otherwise = go later
    go [(_, c, w)] = (c, w)
    go [] = (0, 0)

-- | Voice @i@'s pitch at time @t@.
voicePitch :: Int -> Time -> Note 12
voicePitch i t =
  let (centre, width) = band t
      place = fromIntegral i / fromIntegral (voices - 1) - 0.5
   in Note (round (centre + width * place)) 0

-- | Each voice re-reads the band on its own cycle, from 5/8 to 2 whole
-- notes, shuffled so neighbours are out of phase.
period :: Int -> Time
period i = fromIntegral (5 + (i * 7) `mod` 12) / 8

-- | Voices enter one by one over the opening, and leave from the bottom
-- up at the end so the high voices fade last.
entrance, exit :: Int -> Time
entrance i = fromIntegral i / 2
exit i = end - 8 + fromIntegral i * 8 / fromIntegral voices

-- | Sample a voice and tie repeated pitches into long notes.
voiceLine :: Int -> Horizontal [Note 12]
voiceLine i =
  rest (entrance i) <> tied (takeWhile ((< exit i) . fst) samples)
  where
    samples = [(t, voicePitch i t) | t <- iterate (+ period i) (entrance i)]
    tied ((t, p) : more) =
      let others = dropWhile ((== p) . snd) more
          next = case others of
            (t', _) : _ -> t'
            [] -> exit i
       in hit (next - t) [p] <> tied others
    tied [] = mempty

-- | The band breathes: it opens quietly, grows into the corridor, falls
-- back, and fades away.
bandSwell :: Envelope
bandSwell =
  envelope
    [(0, 0.15), (6, 0.55), (12, 0.6), (18, 0.7), (24, 0.85), (28, 0.5), (32, 0.6), (38, 0.5), (44, 0)]

------------------------------------------------------------------------------
-- The rumble

-- | Lay out (start, duration, notes) events as one line, with rests
-- between. Events must be in order and must not overlap.
timeline :: [(Time, Time, a)] -> Horizontal a
timeline = go 0
  where
    go _ [] = mempty
    go clock ((t, d, x) : more) = rest (t - clock) <> hit d x <> go (t + d) more

midi :: [Int] -> [Note 12]
midi = fmap fromMidi

-- | Close clusters down where neighbouring semitones beat against each
-- other and blur into a growl.
subCluster :: Horizontal [Note 12]
subCluster =
  rest 2
    <> foldMap
      (\(d, ps) -> hit d (midi ps))
      [ (4, [24, 25, 26])
      , (6, [26, 27, 28, 29])
      , (6, [28, 29, 30])
      , (6, [31, 32])
      , (4, [23, 24, 25, 26])
      , (6, [21, 22, 23, 24, 25])
      , (6, [24, 26, 27])
      , (4, [24, 25])
      ]

subSwell :: Envelope
subSwell =
  envelope
    [ (0, 0), (4, 0.6), (8, 0.3), (12, 0.8), (16, 0.4), (20, 0.2), (24, 0.15)
    , (28, 0.6), (31, 1), (34, 0.7), (36, 1), (40, 0.4), (44, 0)
    ]

-- | A deterministic stream of pseudo-random numbers (a linear
-- congruential generator), so the rolls are irregular but repeatable.
randoms :: Int -> [Int]
randoms = drop 1 . iterate (\x -> (x * 1103515245 + 12345) `mod` 2147483648)

-- | Timpani rolls between two low drums. Stroke lengths vary at random so
-- the roll never becomes a beat.
rolls :: Horizontal [Note 12]
rolls = timeline (window 8 14 7 <> window 26 42 99)
  where
    window from to seed =
      let lengths = fmap (\r -> [1 / 32, 3 / 64, 1 / 24, 1 / 16] !! ((r `div` 65536) `mod` 4)) (randoms seed)
          onsets = takeWhile (< to) (scanl (+) from lengths)
       in [ (t, min d (to - t), midi [drum])
          | (t, d, drum) <- zip3 onsets lengths (cycle [33, 36])
          ]

-- | Thunder: rolls that surge and break.
rollSwell :: Envelope
rollSwell =
  envelope
    [ (8, 0.05), (11, 0.8), (14, 0), (26, 0.05), (30, 0.7), (63 / 2, 1), (33, 0.3)
    , (35, 0.9), (73 / 2, 1), (39, 0.4), (42, 0)
    ]

-- | The General MIDI seashore pitched far down: a slow wash of noise.
wash :: Horizontal [Note 12]
wash = rest 4 <> foldMap (\p -> hit 5 (midi [p])) [36, 31, 34, 29, 33, 28, 31, 30]

washSwell :: Envelope
washSwell = envelope [(0, 0), (6, 0.4), (14, 0.6), (20, 0.2), (26, 0.5), (32, 0.9), (38, 0.6), (44, 0)]

------------------------------------------------------------------------------

song :: [Swelled [Horizontal [Note 12]]]
song =
  [ swell bandSwell (fmap voiceLine [0 .. voices - 1])
  , swell subSwell [subCluster]
  , swell rollSwell [rolls]
  , swell washSwell [wash]
  ]

piece :: Piece
piece =
  Piece
    { pieceName = "stargate"
    , pieceDescription = "Original sound-mass piece with rumble, in the style of the 2001 Star Gate sequence"
    , pieceTempo = 60
    , piecePrograms =
        replicate 4 48 -- strings, low in the band
          <> replicate 4 52 -- choir
          <> [94, 94, 89, 89] -- halo and warm pads on top
          <> [19, 47, 122] -- rumble: church organ, timpani, seashore
    , pieceVelocity = 80
    , pieceReverb = 100
    , pieceMusic = song
    }
