-- | Piecewise-constant signals with instantaneous values.
--
-- A 'Signal' is a step function of 'Time' that can also take a different
-- value /exactly at/ a breakpoint. That one extra value is what lets the
-- same type carry both step values (held state) and events (values that
-- exist only at an instant).
--
-- The breakpoint list is lazy and may be infinite, so signals can describe
-- music that never ends; consumers only force as much as they observe.
module Music.FRP.Signal
  ( Signal (..)
  , Change (..)
  , valueAt
  , occurrences
  , fromOccurrences
  , steps
  , shiftS
  , scaleS
  , cutS
  ) where

import Control.Applicative (liftA2)
import Music.FRP.Event
import Music.FRP.Time

-- | A breakpoint: at time @t@ the signal takes the instantaneous value
-- @now@, and from just after @t@ until the next breakpoint it takes @after@.
data Change a = Change !Time a a
  deriving (Eq, Show)

instance Functor Change where
  fmap f (Change t i a) = Change t (f i) (f a)

-- | @Signal initial changes@: the value is @initial@ before the first
-- breakpoint. Breakpoint times are strictly increasing.
data Signal a = Signal a [Change a]
  deriving (Show)

instance Functor Signal where
  fmap f (Signal a cs) = Signal (f a) (fmap (fmap f) cs)

-- | Pointwise combination; the breakpoints of the result are the union of
-- the breakpoints of the inputs.
instance Applicative Signal where
  pure a = Signal a []
  liftA2 f (Signal a0 as0) (Signal b0 bs0) = Signal (f a0 b0) (go a0 b0 as0 bs0)
    where
      go _ _ [] [] = []
      go _ cb (Change t ia aa : as) [] =
        Change t (f ia cb) (f aa cb) : go aa cb as []
      go ca _ [] (Change t ib ab : bs) =
        Change t (f ca ib) (f ca ab) : go ca ab [] bs
      go ca cb as@(Change ta ia aa : as') bs@(Change tb ib ab : bs') =
        case compare ta tb of
          LT -> Change ta (f ia cb) (f aa cb) : go aa cb as' bs
          GT -> Change tb (f ca ib) (f ca ab) : go ca ab as bs'
          EQ -> Change ta (f ia ib) (f aa ab) : go aa ab as' bs'
  sf <*> sa = liftA2 id sf sa

-- | Sample a signal. Walks the breakpoint list, so only use it on times
-- you know the signal reaches.
valueAt :: Signal a -> Time -> a
valueAt (Signal a0 cs0) t = go a0 cs0
  where
    go a [] = a
    go a (Change t' i aft : cs) = case compare t t' of
      LT -> a
      EQ -> i
      GT -> go aft cs

-- | Every instant at which an event signal fires, in order.
occurrences :: Signal (Event a) -> [(Time, a)]
occurrences (Signal _ cs) = [(t, x) | Change t (Event x) _ <- cs]

-- | Build an event signal from occurrences sorted by time. If several
-- occurrences share an instant, only the first is kept.
fromOccurrences :: [(Time, a)] -> Signal (Event a)
fromOccurrences = Signal NoEvent . go
  where
    go [] = []
    go ((t, x) : rest) =
      Change t (Event x) NoEvent : go (dropWhile ((== t) . fst) rest)

-- | A step signal: @initial@ until the first time, then each value from its
-- time onward. Times must be sorted; for equal times the first wins.
steps :: a -> [(Time, a)] -> Signal a
steps a0 = Signal a0 . go
  where
    go [] = []
    go ((t, x) : rest) = Change t x x : go (dropWhile ((== t) . fst) rest)

-- | Shift a signal later in time (or earlier, for negative offsets).
shiftS :: Time -> Signal a -> Signal a
shiftS dt (Signal a cs) = Signal a [Change (t + dt) i x | Change t i x <- cs]

-- | Scale time by a positive factor: @scaleS 2@ makes everything twice as
-- long.
scaleS :: Rational -> Signal a -> Signal a
scaleS r (Signal a cs)
  | r <= 0 = error "Music.FRP.Signal.scaleS: factor must be positive"
  | otherwise = Signal a [Change (t * r) i x | Change t i x <- cs]

-- | Drop every breakpoint at or after the given time. The signal keeps
-- its last value forever, and an event signal stops firing.
cutS :: Time -> Signal a -> Signal a
cutS t (Signal a cs) = Signal a (takeWhile (\(Change t' _ _) -> t' < t) cs)
