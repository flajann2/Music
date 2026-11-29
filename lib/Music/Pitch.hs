{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds           #-}

-- | Hierarchical pitch, after Dmitri Tymoczko.
--
-- A pitch is never absolute. A @'Note' n@ is a degree of /some/ @n@-note
-- scale, and a @'Scale' c s@ says how a @c@-note scale sits inside an
-- @s@-note scale. A melody written in chord tones (@Note 3@) is realised
-- through a chord (@Scale 3 7@) into a key (@Scale 7 12@) and lands on the
-- chromatic scale, where @0 :: Note 12@ is middle C.
--
-- Change the chord or the key and every note that depends on it follows.
module Music.Pitch
  ( -- * Notes
    Note (..)
  , sharp
  , flat
  , natural
  , octaves
  , pitchClass
  , octaveOf
  , clampOctave

    -- * Scales
  , Scale
  , scaleMembers
  , mkScale
  , applyScale
  , within
  , transposeScale
  , rotateScale
  , mode

    -- ** Pulling notes back into a scale
  , degreeBelow
  , degreeAbove
  , degreeNearest
  , snapToScale

    -- ** Scales in the chromatic scale
  , chromatic
  , diatonic
  , major
  , minor
  , ionian
  , dorian
  , phrygian
  , lydian
  , mixolydian
  , aeolian
  , locrian
  , harmonicMinor
  , melodicMinor
  , majorPentatonic
  , minorPentatonic
  , wholeTone
  , octatonic

    -- ** Chords in a diatonic scale
  , triad
  , seventh
  , power
  , sus2
  , sus4
  , quartal

    -- ** Chords in the chromatic scale
  , majorTriad
  , minorTriad
  , diminishedTriad
  , augmentedTriad
  , major7
  , dominant7
  , minor7
  , halfDiminished7

    -- * MIDI
  , midiNote
  , fromMidi
  , pitch
  , noteName

    -- * Re-exports
  , KnownNat
  , Nat
  ) where

import Music.Internal.Nat

------------------------------------------------------------------------------
-- Notes

-- | A degree of an @n@-note scale, plus an accidental.
--
-- Degrees are unbounded: in a 7-note scale, degree 7 is the tonic an
-- octave up and degree -1 is the leading tone below.
--
-- The accidental is a shift in the /enclosing/ scale, applied by
-- 'applyScale'. So @sharp 3 :: Note 7@ realised through 'diatonic' is
-- F♯: degree 3 is F, and the sharp is one chromatic step.
--
-- Number literals are degrees: @2 :: Note 7@ is the third degree.
data Note (n :: Nat) = Note
  { noteDegree :: !Int
  , noteAccidental :: !Int
  }
  deriving (Eq, Ord, Show)

instance Num (Note n) where
  Note d1 a1 + Note d2 a2 = Note (d1 + d2) (a1 + a2)
  Note d1 a1 - Note d2 a2 = Note (d1 - d2) (a1 - a2)
  Note d1 a1 * Note d2 a2 = Note (d1 * d2) (a1 * a2)
  negate (Note d a) = Note (negate d) (negate a)
  abs (Note d a) = Note (abs d) a
  signum (Note d _) = Note (signum d) 0
  fromInteger k = Note (fromInteger k) 0

sharp, flat, natural :: Note n -> Note n
sharp (Note d a) = Note d (a + 1)
flat (Note d a) = Note d (a - 1)
natural (Note d _) = Note d 0

-- | Move by whole octaves of the note's own scale.
octaves :: forall n. KnownNat n => Int -> Note n -> Note n
octaves k (Note d a) = Note (d + k * natInt @n) a

-- | The degree within one octave, in @[0, n)@.
pitchClass :: forall n. KnownNat n => Note n -> Int
pitchClass (Note d _) = d `mod` natInt @n

-- | Which octave of the scale the note is in (0 is the octave starting at
-- degree 0).
octaveOf :: forall n. KnownNat n => Note n -> Int
octaveOf (Note d _) = d `div` natInt @n

-- | Move a note by as few whole octaves as possible so its degree lies in
-- @[lo, hi]@. Notes already in range stay put. If the range is narrower
-- than an octave and no octave fits, the note goes to whichever octave
-- lands closest to the range.
clampOctave :: forall n. KnownNat n => (Int, Int) -> Note n -> Note n
clampOctave (lo, hi) (Note d a) = case fits of
  [] -> Note (if distance up <= distance down then up else down) a
  x : xs -> Note (foldr closer x xs) a
  where
    n = natInt @n
    up = lo + (d - lo) `mod` n -- lowest candidate >= lo
    down = up - n
    fits = takeWhile (<= hi) [up, up + n ..]
    closer x y = if abs (x - d) < abs (y - d) then x else y
    distance x
      | x < lo = lo - x
      | x > hi = x - hi
      | otherwise = 0

------------------------------------------------------------------------------
-- Scales

-- | A @c@-note scale inside an @s@-note scale: @c@ strictly increasing
-- members spanning less than an octave of the enclosing scale. The first
-- member is degree 0, the root.
--
-- Scales are values, so a key change or a chord change is just a
-- different 'Scale' (see 'transposeScale' and 'rotateScale').
newtype Scale (c :: Nat) (s :: Nat) = Scale [Int]
  deriving (Eq, Ord, Show)

-- | The members, as degrees of the enclosing scale.
scaleMembers :: Scale c s -> [Int]
scaleMembers (Scale ms) = ms

-- | Build a scale, checking that it has exactly @c@ strictly increasing
-- members spanning less than @s@.
mkScale :: forall c s. (KnownNat c, KnownNat s) => [Int] -> Scale c s
mkScale ms
  | length ms /= c = bad ("needs exactly " <> show c <> " members")
  | not (and (zipWith (<) ms (drop 1 ms))) = bad "members must be strictly increasing"
  | spanOf ms >= s = bad ("members must span less than " <> show s)
  | otherwise = Scale ms
  where
    c = natInt @c
    s = natInt @s
    spanOf xs = case (xs, reverse xs) of
      (x : _, y : _) -> y - x
      _ -> 0
    bad msg = error ("Music.Pitch.mkScale " <> show ms <> ": " <> msg)

-- | Realise a note of the inner scale in the enclosing scale.
applyScale :: forall c s. (KnownNat c, KnownNat s) => Scale c s -> Note c -> Note s
applyScale (Scale ms) (Note d a) =
  let (o, i) = d `divMod` natInt @c
   in Note (ms !! i + o * natInt @s + a) 0

-- | Compose scales: a chord inside a key gives the chord's pitches.
--
-- > triad `within` diatonic == majorTriad
within :: (KnownNat b, KnownNat c) => Scale a b -> Scale b c -> Scale a c
within (Scale ms) outer = Scale [noteDegree (applyScale outer (Note m 0)) | m <- ms]

-- | Tymoczko's scalar transposition /T/: move every member by @k@ steps of
-- the enclosing scale. @transposeScale 7 diatonic@ is G major.
transposeScale :: Int -> Scale c s -> Scale c s
transposeScale k (Scale ms) = Scale (fmap (+ k) ms)

-- | Tymoczko's chordal transposition /t/ (inversion): the same set of
-- pitch classes, with degree 0 moved @k@ members up. @rotateScale 1 triad@
-- is the first inversion.
rotateScale :: forall c s. (KnownNat c, KnownNat s) => Int -> Scale c s -> Scale c s
rotateScale k sc =
  Scale [noteDegree (applyScale sc (Note (i + k) 0)) | i <- [0 .. natInt @c - 1]]

-- | The @k@-th mode, kept on the same root: @mode 1 diatonic@ is C dorian.
mode :: forall c s. (KnownNat c, KnownNat s) => Int -> Scale c s -> Scale c s
mode k sc =
  let rotated = rotateScale k sc
   in transposeScale (rootOf sc - rootOf rotated) rotated
  where
    rootOf (Scale (m : _)) = m
    rootOf (Scale []) = 0

-- | The highest scale degree whose realisation is at or below the note.
degreeBelow :: forall c s. (KnownNat c, KnownNat s) => Scale c s -> Note s -> Note c
degreeBelow sc (Note d a) = Note (climb start) 0
  where
    c = natInt @c
    s = natInt @s
    target = d + a
    image j = noteDegree (applyScale sc (Note j 0))
    start = c * ((target - image 0) `div` s)
    climb j
      | image (j + 1) <= target = climb (j + 1)
      | otherwise = j

-- | The lowest scale degree whose realisation is at or above the note.
degreeAbove :: (KnownNat c, KnownNat s) => Scale c s -> Note s -> Note c
degreeAbove sc x =
  let j = degreeBelow sc x
   in if applyScale sc j == Note (noteDegree x + noteAccidental x) 0 then j else j + 1

-- | The nearest scale degree; ties go down.
degreeNearest :: (KnownNat c, KnownNat s) => Scale c s -> Note s -> Note c
degreeNearest sc x =
  let lo = degreeBelow sc x
      hi = degreeAbove sc x
      target = noteDegree x + noteAccidental x
      dist j = abs (noteDegree (applyScale sc j) - target)
   in if dist hi < dist lo then hi else lo

-- | Move a note to the nearest member of a scale (ties go down).
snapToScale :: (KnownNat c, KnownNat s) => Scale c s -> Note s -> Note s
snapToScale sc = applyScale sc . degreeNearest sc

------------------------------------------------------------------------------
-- Named scales

chromatic :: Scale 12 12
chromatic = mkScale [0 .. 11]

-- | The major scale on C.
diatonic :: Scale 7 12
diatonic = mkScale [0, 2, 4, 5, 7, 9, 11]

major, minor, ionian, dorian, phrygian, lydian, mixolydian, aeolian, locrian :: Scale 7 12
major = diatonic
minor = aeolian
ionian = diatonic
dorian = mode 1 diatonic
phrygian = mode 2 diatonic
lydian = mode 3 diatonic
mixolydian = mode 4 diatonic
aeolian = mode 5 diatonic
locrian = mode 6 diatonic

harmonicMinor, melodicMinor :: Scale 7 12
harmonicMinor = mkScale [0, 2, 3, 5, 7, 8, 11]
melodicMinor = mkScale [0, 2, 3, 5, 7, 9, 11]

majorPentatonic, minorPentatonic :: Scale 5 12
majorPentatonic = mkScale [0, 2, 4, 7, 9]
minorPentatonic = mkScale [0, 3, 5, 7, 10]

wholeTone :: Scale 6 12
wholeTone = mkScale [0, 2, 4, 6, 8, 10]

octatonic :: Scale 8 12
octatonic = mkScale [0, 1, 3, 4, 6, 7, 9, 10]

-- | Root, third and fifth of whatever diatonic scale it sits in.
triad :: Scale 3 7
triad = mkScale [0, 2, 4]

seventh :: Scale 4 7
seventh = mkScale [0, 2, 4, 6]

power :: Scale 2 7
power = mkScale [0, 4]

sus2, sus4, quartal :: Scale 3 7
sus2 = mkScale [0, 1, 4]
sus4 = mkScale [0, 3, 4]
quartal = mkScale [0, 3, 6]

majorTriad, minorTriad, diminishedTriad, augmentedTriad :: Scale 3 12
majorTriad = mkScale [0, 4, 7]
minorTriad = mkScale [0, 3, 7]
diminishedTriad = mkScale [0, 3, 6]
augmentedTriad = mkScale [0, 4, 8]

major7, dominant7, minor7, halfDiminished7 :: Scale 4 12
major7 = mkScale [0, 4, 7, 11]
dominant7 = mkScale [0, 4, 7, 10]
minor7 = mkScale [0, 3, 7, 10]
halfDiminished7 = mkScale [0, 3, 6, 10]

------------------------------------------------------------------------------
-- MIDI

-- | The MIDI note number; @0 :: Note 12@ is middle C (MIDI 60).
midiNote :: Note 12 -> Int
midiNote (Note d a) = 60 + d + a

fromMidi :: Int -> Note 12
fromMidi m = Note (m - 60) 0

-- | Parse a scientific pitch name: letter, any number of @#@ or @b@, then
-- the octave. @pitch "C4" == 0@ (middle C), @pitch "Eb5" == 15@.
pitch :: String -> Note 12
pitch str = case str of
  l : rest
    | Just base <- lookup l letters
    , (accs, oct) <- span (`elem` "#b") rest
    , [(o, "")] <- reads oct ->
        Note (base + 12 * (o - 4) + length (filter (== '#') accs) - length (filter (== 'b') accs)) 0
  _ -> error ("Music.Pitch.pitch: cannot parse " <> show str)
  where
    letters = zip "CDEFGAB" [0, 2, 4, 5, 7, 9, 11]

-- | Scientific pitch name, e.g. @noteName 1 == "C#4"@.
noteName :: Note 12 -> String
noteName n =
  let m = midiNote n
   in names !! (m `mod` 12) <> show (m `div` 12 - 1)
  where
    names = ["C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B"]
