-- | Rhythm as trees of subdivisions.
--
-- A 'Meter' is a tree whose leaves are durations. The shapes built with
-- '<.>' (split a span in half and fill each half) are rhythmic gestures:
-- 'tortoise' is an even pulse, 'lfan' accelerates, 'rfan' decelerates. A
-- shape is laid over any window of time with 'layout' or 'mopping'.
--
-- The shape vocabulary follows Sandy Maguire's denomusic.
module Music.Rhythm
  ( Meter (..)
  , pulses

    -- * Shapes
  , unit
  , (<.>)
  , tortoise
  , lfan
  , rfan
  , lstack
  , rstack
  , allShapes
  , tuplet
  , subdivide
  , normalize

    -- * Time signatures
  , time2'4
  , time3'4
  , time4'4
  , time6'8
  , stresses

    -- * Laying rhythm out in time
  , layout
  , bars
  , meterLoop
  , mopping
  ) where

import Control.Arrow ((>>>))
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Music.FRP
import Music.Span

-- | A tree of subdivisions with durations at the leaves.
data Meter a
  = Pulse a
  | Group [Meter a]
  deriving (Eq, Ord, Show, Functor, Foldable, Traversable)

-- | The leaf durations, in order.
pulses :: Meter a -> [a]
pulses = toList

-- | A single pulse filling the whole window.
unit :: Meter Rational
unit = Pulse 1

-- | Split the window in half: the left shape in the first half, the right
-- shape in the second.
(<.>) :: Meter Rational -> Meter Rational -> Meter Rational
a <.> b = Group [fmap (/ 2) a, fmap (/ 2) b]

infixr 6 <.>

-- | @2^n@ equal pulses.
tortoise :: Int -> Meter Rational
tortoise n
  | n <= 0 = unit
  | otherwise = tortoise (n - 1) <.> tortoise (n - 1)

-- | Accelerating: a long note, then ever shorter ones (1/2, 1/4, …).
lfan :: Int -> Meter Rational
lfan n
  | n <= 0 = unit
  | otherwise = unit <.> lfan (n - 1)

-- | Decelerating: ever longer notes, ending on a long one.
rfan :: Int -> Meter Rational
rfan n
  | n <= 0 = unit
  | otherwise = rfan (n - 1) <.> unit

-- | Zig-zag: the long note alternates sides at each level.
lstack, rstack :: Int -> Meter Rational
lstack n
  | n <= 0 = unit
  | otherwise = unit <.> rstack (n - 1)
rstack n
  | n <= 0 = unit
  | otherwise = lstack (n - 1) <.> unit

-- | Every binary shape with exactly @n@ pulses.
allShapes :: Int -> [Meter Rational]
allShapes n
  | n <= 0 = []
  | n == 1 = [unit]
  | otherwise =
      [l <.> r | k <- [1 .. n - 1], l <- allShapes k, r <- allShapes (n - k)]

-- | @k@ equal pulses (a triplet is @tuplet 3@).
tuplet :: Int -> Meter Rational
tuplet k
  | k <= 0 = unit
  | otherwise = Group (replicate k (Pulse (1 / fromIntegral k)))

-- | Split every pulse into @k@ equal parts.
subdivide :: Int -> Meter Rational -> Meter Rational
subdivide k m
  | k <= 1 = m
  | otherwise = go m
  where
    go (Pulse r) = Group (replicate k (Pulse (r / fromIntegral k)))
    go (Group ms) = Group (fmap go ms)

-- | Scale the durations so they add up to 1.
normalize :: Meter Rational -> Meter Rational
normalize m = case sum m of
  0 -> m
  total -> fmap (/ total) m

-- | One bar of each, normalised to length 1, grouped by beat.
time2'4, time3'4, time4'4, time6'8 :: Meter Rational
time2'4 = Group [Pulse (1 / 2), Pulse (1 / 2)]
time3'4 = Group [Pulse (1 / 3), Pulse (1 / 3), Pulse (1 / 3)]
time4'4 = Group [Group [Pulse (1 / 4), Pulse (1 / 4)], Group [Pulse (1 / 4), Pulse (1 / 4)]]
time6'8 = Group [Group (replicate 3 (Pulse (1 / 6))), Group (replicate 3 (Pulse (1 / 6)))]

-- | Annotate each pulse with its metric stress: 0 for the downbeat, larger
-- numbers for weaker beats. A pulse's stress is the depth of the
-- outermost group it begins, so in 4/4 the beats are 0, 2, 1, 2.
stresses :: Meter a -> Meter (Int, a)
stresses = go 0 0
  where
    go _ s (Pulse a) = Pulse (s, a)
    go depth s (Group ms) =
      Group (zipWith (go (depth + 1)) (s : repeat (depth + 1)) ms)

-- | Onsets and durations of a shape laid over a window of the given
-- length starting at 0.
layout :: Time -> Meter Rational -> [(Time, Time)]
layout window m =
  let ds = fmap (* window) (pulses (normalize m))
   in zip (scanl (+) 0 ds) ds

-- | @n@ bars of a meter, each @barLength@ long. Each event carries the
-- pulse's stress (0 = downbeat).
bars :: Int -> Time -> Meter Rational -> SF x (Event (Span Int))
bars n barLength m = meterLoop barLength m >>> cutoff (fromIntegral n * barLength)

-- | A meter repeated forever, as in 'bars'.
meterLoop :: Time -> Meter Rational -> SF x (Event (Span Int))
meterLoop barLength m =
  discrete
    [ (barStart + t, Span d s)
    | barStart <- fmap ((* barLength) . fromIntegral) [0 :: Integer ..]
    , ((t, d), s) <- zip (layout barLength m) (fmap fst (pulses (stresses m)))
    ]

-- | Fill the time between successive events with a rhythm.
--
-- Each incoming event's value is repeated on every pulse of the shape,
-- stretched over the gap until the next event. The last event has no
-- next one, so its window is the given default length.
--
-- > mopping (1/2) (tortoise 2)  -- four even notes per event
mopping :: Time -> Meter Rational -> SF (Event a) (Event (Span a))
mopping lastWindow m =
  withNext >>> SF (fromOccurrences . concatMap expandOne . occurrences)
  where
    expandOne (t, (a, gap)) =
      let window = fromMaybe lastWindow gap
       in [(t + o, Span d a) | (o, d) <- layout window m]
