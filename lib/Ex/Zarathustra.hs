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

-- | Notes by name.
n :: Time -> [String] -> Horizontal [Note 12]
n d = hit d . fmap pitch

-- | Notes by MIDI number.
m :: Time -> [Int] -> Horizontal [Note 12]
m d = hit d . fmap fromMidi

-- | Start a part a few milliseconds late (1/512 of a whole note is about
-- 8 ms at this tempo), the way real players never quite coincide.
nudge :: Time -> Horizontal a -> Horizontal a
nudge d h = rest d <> h

-- | The harmony, one entry per chord of the piece. Each section voices
-- these in its own register below.
data Chord = CMaj | CMin | FOverC | G7 | CFinal

-- | Where the chords fall. Every statement is three whole notes after a
-- bar of organ; the chords come in the last half of each call. In the
-- climax the chords follow the climbing trumpet.
chordPlan :: [(Time, Time, Chord)]
chordPlan =
  [ (5 / 2, 1 / 8, CMaj), (21 / 8, 3 / 8, CMin) -- I: major turns minor
  , (11 / 2, 1 / 8, CMin), (45 / 8, 3 / 8, CMaj) -- II: minor turns major
  , (17 / 2, 1 / 8, CMaj), (69 / 8, 3 / 8, FOverC) -- III: the climb
  , (9, 1 / 4, CMaj), (37 / 4, 1 / 4, FOverC), (19 / 2, 1 / 2, G7)
  , (10, 2, CFinal)
  ]

-- | Play a section's voicing of every chord, with rests between.
section :: (Chord -> [Int]) -> Horizontal [Note 12]
section voicing = go 0 chordPlan
  where
    go _ [] = mempty
    go clock ((t, d, c) : more) = rest (t - clock) <> m d (voicing c) <> go (t + d) more

------------------------------------------------------------------------------
-- The sections

-- | The rising call that opens every statement: C, G, C.
call :: Horizontal [Note 12]
call = n (1 / 2) ["C4"] <> n (1 / 2) ["G4"] <> n (1 / 2) ["C5"]

trumpet :: Horizontal [Note 12]
trumpet =
  rest 1
    <> call <> n (1 / 8) ["E5"] <> n (3 / 8) ["Eb5"] <> rest 1
    <> call <> n (1 / 8) ["Eb5"] <> n (3 / 8) ["E5"] <> rest 1
    <> call
    <> n (1 / 8) ["E5"] <> n (3 / 8) ["F5"]
    <> n (1 / 4) ["G5"] <> n (1 / 4) ["A5"] <> n (1 / 2) ["B5"]
    <> n 2 ["C6"]

-- | Horns: the chord in the middle of the orchestra.
horns :: Chord -> [Int]
horns = \case
  CMaj -> [60, 64, 67, 72]
  CMin -> [60, 63, 67, 72]
  FOverC -> [60, 65, 69, 72]
  G7 -> [62, 65, 67, 71]
  CFinal -> [64, 67, 72, 76]

-- | Trombones: weight below the horns.
trombones :: Chord -> [Int]
trombones = \case
  CMaj -> [48, 55, 60, 64]
  CMin -> [48, 55, 60, 63]
  FOverC -> [48, 53, 57, 60]
  G7 -> [43, 53, 59, 62]
  CFinal -> [48, 55, 60, 64]

tuba :: Chord -> [Int]
tuba = \case
  G7 -> [31]
  _ -> [36]

-- | Violins: the top of the chord, an octave above the horns.
violins :: Chord -> [Int]
violins = \case
  CMaj -> [72, 76, 79, 84]
  CMin -> [72, 75, 79, 84]
  FOverC -> [72, 77, 81, 84]
  G7 -> [74, 77, 79, 83]
  CFinal -> [76, 79, 84, 88]

cellos :: Chord -> [Int]
cellos = \case
  FOverC -> [41, 48, 53]
  G7 -> [43, 50, 53]
  _ -> [36, 43, 48]

-- | Timpani answer: C and G alternating in eighths for a bar.
timpaniAnswer :: Horizontal [Note 12]
timpaniAnswer = stimes 4 (n (1 / 8) ["C2"] <> n (1 / 8) ["G1"])

timpani :: Horizontal [Note 12]
timpani =
  rest 3 <> timpaniAnswer
    <> rest 2 <> timpaniAnswer
    <> rest 2 <> timpaniAnswer
    <> stimes 48 (n (1 / 32) ["C2"]) <> n (1 / 2) ["C2"] -- roll into the end

-- | The low C that holds everything up.
organ, contrabass :: Horizontal [Note 12]
organ = n 10 ["C1", "C2"] <> n 2 ["C1", "C2", "G2", "C3", "E3", "G3", "C4"]
contrabass = n 12 ["C2"]

-- | Only for the last chord: shimmering strings and voices.
tremoloStrings, choir :: Horizontal [Note 12]
tremoloStrings = rest 10 <> m 2 [67, 72, 76, 79, 84]
choir = rest 10 <> m 2 [60, 64, 67, 72]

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
