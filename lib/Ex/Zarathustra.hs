{-# LANGUAGE DataKinds #-}

-- | "Sunrise", after the opening of Richard Strauss's /Also sprach
-- Zarathustra/ (1896). The composition is in the public domain; this is
-- an original reduction for four voices, written from the shape of the
-- piece rather than copied from any score or recording.
--
-- Three trumpet calls rise C – G – C over a low organ C. The first ends
-- in a major chord turning minor, the second in minor turning major, and
-- both are answered by the timpani. The third call keeps climbing to a
-- full C major chord with organ and a timpani roll.
module Ex.Zarathustra
  ( song
  , piece
  ) where

import Music

-- | A triad of the given quality on a root, spread over two and a half
-- octaves: bass an octave down, then root, third, fifth upward.
tutti :: Scale 3 12 -> String -> [Note 12]
tutti quality root =
  fmap (applyScale (transposeScale (noteDegree (pitch root)) quality)) [-3, 0, 1, 2, 3, 4, 5]

-- | A four-note chord voiced the same way.
tutti7 :: Scale 4 12 -> String -> [Note 12]
tutti7 quality root =
  fmap (applyScale (transposeScale (noteDegree (pitch root)) quality)) [-4, 0, 1, 2, 3, 4, 5]

cMaj, cMin, fMaj, g7 :: [Note 12]
cMaj = tutti majorTriad "C4"
cMin = tutti minorTriad "C4"
fMaj = tutti majorTriad "F3"
g7 = tutti7 dominant7 "G3"

-- | One note (or chord) by name.
n :: Time -> [String] -> Horizontal [Note 12]
n d = hit d . fmap pitch

-- | The rising call that opens every statement: C, G, C.
call :: Horizontal [Note 12]
call = n (1 / 2) ["C4"] <> n (1 / 2) ["G4"] <> n (1 / 2) ["C5"]

-- | Timpani answer: G and C alternating in eighths for a bar.
timpaniAnswer :: Horizontal [Note 12]
timpaniAnswer = stimes 4 (n (1 / 8) ["C2"] <> n (1 / 8) ["G1"])

-- | Statement lengths: the first two last 3 whole notes, the climax 5,
-- after a bar of the organ alone.
trumpet, orchestra, timpani, organ :: Horizontal [Note 12]
trumpet =
  rest 1
    -- I: major turns minor
    <> call <> n (1 / 8) ["E5"] <> n (3 / 8) ["Eb5"] <> rest 1
    -- II: minor turns major
    <> call <> n (1 / 8) ["Eb5"] <> n (3 / 8) ["E5"] <> rest 1
    -- III: the climb
    <> call
    <> n (1 / 8) ["E5"] <> n (3 / 8) ["F5"]
    <> n (1 / 4) ["G5"] <> n (1 / 4) ["A5"] <> n (1 / 2) ["B5"]
    <> n 2 ["C6"]
orchestra =
  rest 1
    <> rest (3 / 2) <> hit (1 / 8) cMaj <> hit (3 / 8) cMin <> rest 1
    <> rest (3 / 2) <> hit (1 / 8) cMin <> hit (3 / 8) cMaj <> rest 1
    <> rest (3 / 2) <> hit (1 / 8) cMaj <> hit (3 / 8) fMaj
    <> hit (1 / 4) cMaj <> hit (1 / 4) fMaj <> hit (1 / 2) g7
    <> hit 2 cMaj
timpani =
  rest 1
    <> rest 2 <> timpaniAnswer
    <> rest 2 <> timpaniAnswer
    <> rest 2 <> timpaniAnswer
    -- a roll on C under the last chord
    <> stimes 48 (n (1 / 32) ["C2"]) <> n (1 / 2) ["C2"]
organ =
  n 10 ["C1", "C2"]
    <> n 2 ["C1", "C2", "G2", "C3", "E3", "G3", "C4"]

-- | Each part's loudness: the calls are strong, the climb grows, and the
-- last chord is full. The timpani drop back before their final roll so it
-- can surge.
song :: [Swelled (Horizontal [Note 12])]
song =
  [ swell (envelope [(0, 0), (1, 0.5), (7, 0.6), (10, 1)]) organ
  , swell (envelope [(0, 0.8), (39 / 4, 0.85), (10, 0.35), (23 / 2, 1)]) timpani
  , swell (envelope [(0, 0.7), (7, 0.75), (10, 1)]) trumpet
  , swell (envelope [(0, 0.75), (7, 0.8), (10, 1)]) orchestra
  ]

piece :: Piece
piece =
  Piece
    { pieceName = "zarathustra"
    , pieceDescription = "Sunrise, after Strauss's Also sprach Zarathustra (public domain)"
    , pieceTempo = 56
    , piecePrograms = [19, 47, 56, 61] -- church organ, timpani, trumpet, brass section
    , pieceVelocity = 90
    , pieceMusic = song
    }
