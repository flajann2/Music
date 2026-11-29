{-# LANGUAGE DerivingStrategies         #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Writing material one thing after another.
module Music.Horizontal
  ( Horizontal (..)
  , hit
  , rest
  , notes
  , loopH
  , durationH
  , horizontal
  , getHorizontal
  ) where

import Control.Arrow (arr, (>>>))
import Music.FRP
import Music.Span

-- | A sequence of timed steps, each a value or a rest. '<>' plays one
-- after the other, so 'foldMap', 'mconcat' and 'Data.Semigroup.stimes'
-- are the main ways to build longer passages:
--
-- > stimes 4 (foldMap (hit (1/8)) [0, 2, 4, 2])
newtype Horizontal a = Horizontal
  { horizontalSteps :: [(Time, Maybe a)]
  }
  deriving stock (Show, Functor, Foldable, Traversable)
  deriving newtype (Semigroup, Monoid)

-- | One value lasting the given time.
hit :: Time -> a -> Horizontal a
hit d a = Horizontal [(d, Just a)]

-- | Silence lasting the given time.
rest :: Time -> Horizontal a
rest d = Horizontal [(d, Nothing)]

-- | Each value in turn, all the same length.
notes :: Time -> [a] -> Horizontal a
notes d = foldMap (hit d)

-- | Repeat forever. Pair with 'cutoff' or 'takeE' to end it.
loopH :: Horizontal a -> Horizontal a
loopH h@(Horizontal ss)
  | sum (fmap fst ss) <= 0 = h
  | otherwise = Horizontal (cycle ss)

-- | Total length. Diverges on 'loopH'.
durationH :: Horizontal a -> Time
durationH = sum . fmap fst . horizontalSteps

-- | Play the passage from time 0, firing a 'Span' at each onset.
horizontal :: Horizontal a -> SF x (Event (Span a))
horizontal (Horizontal ss) =
  discrete
    [ (t, Span d a)
    | ((d, Just a), t) <- zip ss (scanl (+) 0 (fmap fst ss))
    ]

-- | Like 'horizontal' but without durations: just the values at their
-- onsets.
getHorizontal :: Horizontal a -> SF x (Event a)
getHorizontal h = horizontal h >>> arr (fmap getSpan)
