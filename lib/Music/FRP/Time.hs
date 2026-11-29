-- | Musical time.
module Music.FRP.Time
  ( Time
  ) where

-- | Musical time, measured in whole notes from the start of the piece.
--
-- @1/4@ is a quarter note, @1@ is a bar of 4/4. Time is exact (rational),
-- so tuplets and long sums never drift.
type Time = Rational
