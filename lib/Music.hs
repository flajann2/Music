-- | Everything needed to write a piece: import this one module.
--
-- > {-# LANGUAGE Arrows, DataKinds #-}
-- > import Music
module Music
  ( module Music.FRP
  , module Music.Dynamics
  , module Music.Span
  , module Music.Pitch
  , module Music.Vertical
  , module Music.Harmony
  , module Music.Rhythm
  , module Music.Horizontal
  , module Music.Play
  , module Music.Pattern
  , module Music.Mini
  , module Music.MIDI.File

    -- * Arrow notation
  , returnA
  , arr
  , (>>>)
  , (<<<)
  , (***)
  , (&&&)
  , first
  , second

    -- * Repetition
  , stimes
  ) where

import Control.Arrow (arr, first, returnA, second, (&&&), (***), (<<<), (>>>))
import Data.Semigroup (stimes)
import Music.Dynamics
import Music.FRP
import Music.Harmony
import Music.Horizontal
import Music.Mini
import Music.Pattern
import Music.Pitch
import Music.MIDI.File
import Music.Play
import Music.Rhythm
import Music.Span
import Music.Vertical
