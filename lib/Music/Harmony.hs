{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds           #-}

-- | Voice leading: how a chord's voices move to the next chord.
--
-- A 'VoiceLeading' is a transformation of a voiced chord. They form a
-- monoid under sequencing, so a stream of voice-leading events can be
-- accumulated with 'Music.FRP.msumE' and applied to a starting chord to
-- get the current harmony at every moment.
module Music.Harmony
  ( VoiceLeading (..)
  , applyVoiceLeading

    -- * Tymoczko's transpositions
  , scaleStep
  , chordStep
  , voiceLead

    -- * Moving individual voices
  , expand
  , contract
  , moveVoice
  , swapVoices

    -- * Inspecting chords
  , intrinsic
  , motion
  ) where

import Data.List (elemIndex, minimumBy, nub, sort)
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Music.Internal.Nat
import Music.Pitch
import Music.Vertical

-- | A way of moving the @v@ voices of a chord voiced in an @n@-note scale.
newtype VoiceLeading (v :: Nat) (n :: Nat) = VoiceLeading
  { runVoiceLeading :: Vertical v (Note n) -> Vertical v (Note n)
  }

-- | @a <> b@ does @a@ first, then @b@: the order things happen in time.
instance Semigroup (VoiceLeading v n) where
  VoiceLeading f <> VoiceLeading g = VoiceLeading (g . f)

instance Monoid (VoiceLeading v n) where
  mempty = VoiceLeading id

-- | Shows what happens to the chord @0, 1, …, v-1@.
instance KnownNat v => Show (VoiceLeading v n) where
  show vl =
    let before = voiceList (iota :: Vertical v (Note n))
        after = voiceList (applyVoiceLeading vl iota)
     in unwords
          [ show (noteDegree a) <> "→" <> show (noteDegree b)
          | (a, b) <- zip before after
          ]

applyVoiceLeading :: VoiceLeading v n -> Vertical v (Note n) -> Vertical v (Note n)
applyVoiceLeading = runVoiceLeading

-- | Tymoczko's /T/: every voice moves @k@ steps along the scale.
scaleStep :: Int -> VoiceLeading v n
scaleStep k = VoiceLeading (fmap (+ Note k 0))

-- | Tymoczko's /t/: every voice moves @k@ steps along the chord's own
-- pitch classes, keeping the same chord. @chordStep 1@ on a C major triad
-- in root position gives first inversion.
chordStep :: forall v n. KnownNat n => Int -> VoiceLeading v n
chordStep k = VoiceLeading $ \ch -> fmap (stepWithin @n (intrinsic ch) k) ch

-- | The chord's pitch classes, sorted: the scale the chord itself forms.
intrinsic :: forall n v. KnownNat n => Vertical v (Note n) -> [Int]
intrinsic = sort . nub . fmap (pitchClass @n) . voiceList

stepWithin :: forall n. KnownNat n => [Int] -> Int -> Note n -> Note n
stepWithin [] _ x = x
stepWithin pcs k (Note d a) =
  let n = natInt @n
      m = length pcs
      (o, pc) = d `divMod` n
      i = fromMaybe 0 (elemIndex pc pcs)
      (o', i') = (o * m + i + k) `divMod` m
   in Note (pcs !! i' + o' * n) a

-- | Total distance the voices travel between two voicings.
motion :: Vertical v (Note n) -> Vertical v (Note n) -> Int
motion a b =
  sum (zipWith (\x y -> abs (noteDegree x - noteDegree y)) (voiceList a) (voiceList b))

-- | Move the chord so that degree @from@ goes to degree @to@ (e.g.
-- @voiceLead 0 3@: I to IV), choosing the smoothest way: each voice moves
-- to a tone of the new chord so the total motion is as small as possible.
--
-- This searches every combination of a scalar transposition /T/ (up or
-- down) with a chordal one /t/, so the chord quality is preserved.
voiceLead :: forall v n. KnownNat n => Int -> Int -> VoiceLeading v n
voiceLead from to = VoiceLeading $ \ch ->
  let n = natInt @n
      d0 = (to - from) `mod` n
      m = length (intrinsic ch)
      candidates =
        [ (motion ch r, abs k, r)
        | d <- [d0, d0 - n]
        , k <- [negate m .. m]
        , let r = applyVoiceLeading (scaleStep d <> chordStep k) ch
        ]
      third (_, _, r) = r
   in third (minimumBy (comparing (\(c, k, _) -> (c, k))) candidates)

-- | Swap the pitch classes of two voices by moving them /apart/: the lower
-- voice drops to the upper voice's pitch class and the upper voice rises
-- to the lower's. Repeating it makes the interval grow.
expand :: forall v n. KnownNat n => Int -> Int -> VoiceLeading v n
expand i j = VoiceLeading $ \ch ->
  let n = natInt @n
      ((lo, src), (hi, dst)) = ordered ch i j
      d = n - (noteDegree hi - noteDegree lo) `mod` n
   in overVoice src (subtract (Note d 0)) (overVoice dst (+ Note d 0) ch)

-- | Swap the pitch classes of two voices by moving them /together/: the
-- inverse direction of 'expand'.
contract :: forall v n. KnownNat n => Int -> Int -> VoiceLeading v n
contract i j = VoiceLeading $ \ch ->
  let n = natInt @n
      ((lo, src), (hi, dst)) = ordered ch i j
      d = (noteDegree hi - noteDegree lo) `mod` n
   in overVoice src (+ Note d 0) (overVoice dst (subtract (Note d 0)) ch)

-- | The two voices as ((lower note, its index), (higher note, its index)).
ordered :: Vertical v (Note n) -> Int -> Int -> ((Note n, Int), (Note n, Int))
ordered ch i j =
  let a = (getVoice i ch, i)
      b = (getVoice j ch, j)
   in if fst a <= fst b then (a, b) else (b, a)

-- | Move one voice by @k@ scale steps.
moveVoice :: Int -> Int -> VoiceLeading v n
moveVoice i k = VoiceLeading (overVoice i (+ Note k 0))

-- | Exchange the notes of two voices outright.
swapVoices :: Int -> Int -> VoiceLeading v n
swapVoices i j = VoiceLeading $ \ch ->
  setVoice i (getVoice j ch) (setVoice j (getVoice i ch) ch)
