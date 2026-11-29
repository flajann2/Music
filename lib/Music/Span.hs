-- | A value that lasts for a while.
module Music.Span
  ( Span (..)
  ) where

import Music.FRP.Time

-- | Something sounding for a duration, e.g. @Span (1/4) note@. Event
-- streams of spans are how notes are represented: the event says /when/ a
-- note starts and the span says /how long/ it lasts.
data Span a = Span
  { spanDuration :: Time
  , getSpan :: a
  }
  deriving (Eq, Ord, Show, Functor, Foldable, Traversable)
