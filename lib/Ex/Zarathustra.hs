{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DataKinds #-}

-- | "Sunrise", after the opening of Richard Strauss's /Also sprach
-- Zarathustra/ (1896). The composition is in the public domain; this is
-- an original orchestration, written from the shape of the piece rather
-- than copied from any score or recording.
--
-- Three trumpet calls rise C – G – C over a low organ C. The first ends
-- in a major chord turning minor, the second in minor turning major, and
-- both are answered by the timpani. The third call keeps climbing to a
-- full C major chord.
--
-- Richness comes from orchestration: each section voices the chords in
-- its own register, the trumpets are doubled, sections are offset by a few
-- milliseconds so they never strike with machine precision, everything
-- swells, and the piece asks the synth for a large hall reverb.
module Ex.Zarathustra
  ( song
  , piece
  ) where

import Music

------------------------------------------------------------------------------
-- Building blocks

-- | Start a part a few milliseconds late (1/512 of a whole note is about
-- 8 ms at this tempo), the way real players never quite coincide.
nudge :: Time -> Horizontal a -> Horizontal a
nudge d h = rest d <> h

-- | The harmony, one entry per chord of the piece. Each section voices
-- these in its own register below.
data Chord = CMaj | CMin | FOverC | G7 | CFinal

-- | Where the chords fall, in eighths. Every statement is three whole notes
-- after a bar of organ; the chords come in the last half of each call. In the
-- climax the chords follow the climbing trumpet.
chordPlan :: Horizontal Chord
chordPlan = foldMap (beatsOf named (1 / 8))
  [ "~@20 C Cm@3" -- I: major turns minor
  , "~@20 Cm C@3" -- II: minor turns major
  , "~@20 C F@3 C@2 F@2 G7@4" -- III: the climb
  , "end@16"
  ]
  where
    named = \case
      "C" -> Just CMaj
      "Cm" -> Just CMin
      "F" -> Just FOverC
      "G7" -> Just G7
      "end" -> Just CFinal
      _ -> Nothing

-- | Play a section's voicing of every chord.
section :: (Chord -> [Note 12]) -> Horizontal [Note 12]
section voicing = fmap voicing chordPlan

------------------------------------------------------------------------------
-- The sections

-- | The rising call opens every statement: C, G, C.
trumpet :: Horizontal [Note 12]
trumpet = foldMap (beats (1 / 8))
  [ "~@8"
  , "c5@4 g5@4 c6@4 e6 ef6@3 ~@8"
  , "c5@4 g5@4 c6@4 ef6 e6@3 ~@8"
  , "c5@4 g5@4 c6@4 e6 f6@3 g6@2 a6@2 b6@4 c7@16"
  ]

-- | Horns: the chord in the middle of the orchestra.
horns :: Chord -> [Note 12]
horns = spell . \case
  CMaj -> "c5 e5 g5 c6"
  CMin -> "c5 ef5 g5 c6"
  FOverC -> "c5 f5 a5 c6"
  G7 -> "d5 f5 g5 b5"
  CFinal -> "e5 g5 c6 e6"

-- | Trombones: weight below the horns.
trombones :: Chord -> [Note 12]
trombones = spell . \case
  CMaj -> "c4 g4 c5 e5"
  CMin -> "c4 g4 c5 ef5"
  FOverC -> "c4 f4 a4 c5"
  G7 -> "g3 f4 b4 d5"
  CFinal -> "c4 g4 c5 e5"

tuba :: Chord -> [Note 12]
tuba = spell . \case
  G7 -> "g2"
  _ -> "c3"

-- | Violins: the top of the chord, an octave above the horns.
violins :: Chord -> [Note 12]
violins = spell . \case
  CMaj -> "c6 e6 g6 c7"
  CMin -> "c6 ef6 g6 c7"
  FOverC -> "c6 f6 a6 c7"
  G7 -> "d6 f6 g6 b6"
  CFinal -> "e6 g6 c7 e7"

cellos :: Chord -> [Note 12]
cellos = spell . \case
  FOverC -> "f3 c4 f4"
  G7 -> "g3 d4 f4"
  _ -> "c3 g3 c4"

-- | Timpani answer: C and G alternating in eighths for a bar. Then they roll
-- into the end.
timpani :: Horizontal [Note 12]
timpani = foldMap (beats 1)
  [ "~@3 [c3 g2]*4"
  , "~@2 [c3 g2]*4"
  , "~@2 [c3 g2]*4"
  , "c3*32 [c3*16 c3]"
  ]

-- | The low C that holds everything up.
organ, contrabass :: Horizontal [Note 12]
organ = beats 1 "[c2,c3]@10 [c2,c3,g3,c4,e4,g4,c5]@2"
contrabass = phrase 12 "c3"

-- | Only for the last chord: shimmering strings and voices.
tremoloStrings, choir :: Horizontal [Note 12]
tremoloStrings = beats 1 "~@10 [g5,c6,e6,g6,c7]@2"
choir = beats 1 "~@10 [c5,e5,g5,c6]@2"

------------------------------------------------------------------------------

-- | Calls strong, the climb growing, the last chord full.
brassSwell, stringSwell :: Envelope
brassSwell = envelope [(0, 0.7), (7, 0.75), (10, 1)]
stringSwell = envelope [(0, 0.6), (7, 0.7), (10, 1)]

song :: [Swelled (Horizontal [Note 12])]
song =
  [ sw (envelope [(0, 0), (1, 0.5), (7, 0.6), (10, 1)]) organ
  , sw (envelope [(0, 0), (1, 0.6), (7, 0.7), (10, 1)]) contrabass
  , -- The timpani pull back before their final roll so it can surge.
    sw (envelope [(0, 0.8), (39 / 4, 0.85), (10, 0.35), (23 / 2, 1)]) timpani
  , sw brassSwell trumpet
  , sw brassSwell (nudge (1 / 384) trumpet) -- a second trumpet
  , sw brassSwell (nudge (1 / 512) (section horns))
  , sw brassSwell (section trombones)
  , sw brassSwell (nudge (1 / 256) (section tuba))
  , sw stringSwell (nudge (1 / 384) (section violins))
  , sw stringSwell (nudge (1 / 512) (section cellos))
  , sw (envelope [(10, 0.3), (12, 1)]) tremoloStrings
  , sw (envelope [(10, 0.2), (12, 0.9)]) (nudge (1 / 256) choir)
  ]
  where
    -- Twelve parts at full swell add up to about 40 notes in the last
    -- chord, so the whole orchestra plays at half expression (about
    -- -12 dB) to leave the synth headroom.
    sw e = swell (scaleEnvelope 0.5 e)

piece :: Piece
piece =
  Piece
    { pieceName = "zarathustra"
    , pieceDescription = "Sunrise, after Strauss's Also sprach Zarathustra (public domain)"
    , pieceTempo = 56
    , piecePrograms =
        [ 19 -- church organ
        , 43 -- contrabass
        , 47 -- timpani
        , 56 -- trumpet
        , 56 -- trumpet
        , 60 -- French horns
        , 57 -- trombones
        , 58 -- tuba
        , 48 -- violins (string ensemble)
        , 42 -- cellos
        , 44 -- tremolo strings
        , 52 -- choir
        ]
    , pieceVelocity = 100
    , pieceReverb = 110
    , pieceMusic = song
    }
