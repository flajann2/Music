{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE DerivingStrategies  #-}

-- | Simultaneous voices.
module Music.Vertical
  ( Vertical
  , vertical
  , fromListV
  , voiceList
  , vec1
  , vec2
  , vec3
  , vec4
  , getVoice
  , overVoice
  , setVoice
  , iota
  , chord
  , toV
  , fromV
  , perVoice
  ) where

import Music.FRP.SF
import Music.Internal.Nat
import Music.Pitch

-- | Exactly @n@ simultaneous voices, voice 0 first (by convention the
-- lowest).
--
-- The 'Applicative' instance zips voice by voice, so
-- @vec2 f g <*> v@ applies @f@ to the first voice and @g@ to the second.
newtype Vertical (n :: Nat) a = Vertical [a]
  deriving stock (Eq, Ord, Functor, Foldable, Traversable)

instance Show a => Show (Vertical n a) where
  showsPrec d (Vertical xs) =
    showParen (d > 10) $ showString "vertical " . showsPrec 11 xs

instance KnownNat n => Applicative (Vertical n) where
  pure = Vertical . replicate (natInt @n)
  Vertical fs <*> Vertical xs = Vertical (zipWith ($) fs xs)

instance (KnownNat n, Semigroup a) => Semigroup (Vertical n a) where
  Vertical xs <> Vertical ys = Vertical (zipWith (<>) xs ys)

instance (KnownNat n, Monoid a) => Monoid (Vertical n a) where
  mempty = pure mempty

-- | Build from a list of exactly @n@ voices; errors otherwise.
vertical :: forall n a. KnownNat n => [a] -> Vertical n a
vertical xs = case fromListV xs of
  Just v -> v
  Nothing ->
    error $
      "Music.Vertical.vertical: expected "
        <> show (natInt @n)
        <> " voices, got "
        <> show (length xs)

fromListV :: forall n a. KnownNat n => [a] -> Maybe (Vertical n a)
fromListV xs
  | length xs == natInt @n = Just (Vertical xs)
  | otherwise = Nothing

voiceList :: Vertical n a -> [a]
voiceList (Vertical xs) = xs

vec1 :: a -> Vertical 1 a
vec1 a = Vertical [a]

vec2 :: a -> a -> Vertical 2 a
vec2 a b = Vertical [a, b]

vec3 :: a -> a -> a -> Vertical 3 a
vec3 a b c = Vertical [a, b, c]

vec4 :: a -> a -> a -> a -> Vertical 4 a
vec4 a b c d = Vertical [a, b, c, d]

-- | Voice @i@ (counting from 0). Errors if out of range.
getVoice :: Int -> Vertical n a -> a
getVoice i (Vertical xs)
  | i >= 0, (x : _) <- drop i xs = x
  | otherwise = error ("Music.Vertical.getVoice: no voice " <> show i)

overVoice :: Int -> (a -> a) -> Vertical n a -> Vertical n a
overVoice i f (Vertical xs) = Vertical (zipWith g [0 ..] xs)
  where
    g j x = if j == i then f x else x

setVoice :: Int -> a -> Vertical n a -> Vertical n a
setVoice i x = overVoice i (const x)

-- | @0, 1, …, n-1@.
iota :: forall n a. (KnownNat n, Num a) => Vertical n a
iota = Vertical (fmap fromIntegral [0 .. natInt @n - 1])

-- | The first @v@ tones of a chord, stacked upward from its root: with
-- @v@ larger than the chord, tones repeat in higher octaves.
--
-- > chord triad :: Vertical 4 (Note 7)  -- degrees 0, 2, 4, 7
chord :: (KnownNat v, KnownNat c, KnownNat s) => Scale c s -> Vertical v (Note s)
chord sc = fmap (applyScale sc) iota

-- | Turn something of chords into chords of something; e.g. a stream of
-- dyads into a pair of melodies.
toV :: forall v f a. (KnownNat v, Functor f) => f (Vertical v a) -> Vertical v (f a)
toV fa = Vertical [fmap (getVoice i) fa | i <- [0 .. natInt @v - 1]]

-- | The inverse direction, for any 'Applicative' (an 'Event' fires only
-- when every voice fires).
fromV :: Applicative f => Vertical v (f a) -> f (Vertical v a)
fromV = sequenceA

-- | Run one signal function per voice, side by side.
--
-- > perVoice (vec2 bassLine melody) :: SF (Vertical 2 a) (Vertical 2 b)
perVoice :: Vertical v (SF a b) -> SF (Vertical v a) (Vertical v b)
perVoice (Vertical sfs) = SF $ \s ->
  Vertical <$> sequenceA [runSF sf (fmap (getVoice i) s) | (i, sf) <- zip [0 ..] sfs]
