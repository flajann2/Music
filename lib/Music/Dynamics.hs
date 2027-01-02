-- | Loudness that changes over time.
--
-- An 'Envelope' is a smooth curve of loudness from 0 (silent) to 1 (full)
-- over musical time. Wrapping music in 'swell' makes that music's voices
-- follow it. Over MIDI it is sent as expression (controller 11), which
-- FluidSynth follows and which a VCV Rack MIDI-CC module can turn into a
-- control voltage.
module Music.Dynamics
  ( Envelope
  , envelope
  , steady
  , sampleEnvelope
  , envelopeEnd
  , scaleEnvelope
  , Swelled (..)
  , swell
  ) where

import Data.List (sortOn)
import Music.FRP.Time

-- | Loudness keyframes, eased smoothly between and held before the first
-- and after the last.
newtype Envelope = Envelope [(Time, Double)]
  deriving (Eq, Show)

-- | Build an envelope from (time, loudness) points. Loudness is clamped to
-- @[0, 1]@; points are sorted by time.
envelope :: [(Time, Double)] -> Envelope
envelope = Envelope . sortOn fst . fmap (fmap (max 0 . min 1))

-- | The same loudness throughout.
steady :: Double -> Envelope
steady v = envelope [(0, v)]

-- | Loudness at a time.
sampleEnvelope :: Envelope -> Time -> Double
sampleEnvelope (Envelope pts) t = go pts
  where
    go [] = 1
    go ((t0, v0) : more)
      | t <= t0 = v0
      | otherwise = case more of
          [] -> v0
          (t1, v1) : _
            | t >= t1 -> go more
            | otherwise ->
                let x = fromRational ((t - t0) / (t1 - t0))
                    s = x * x * (3 - 2 * x) -- smoothstep
                 in v0 + (v1 - v0) * s

-- | When the last keyframe is; after that the loudness no longer changes.
envelopeEnd :: Envelope -> Time
envelopeEnd (Envelope pts) = foldr (max . fst) 0 pts

-- | Scale every point of an envelope. MIDI expression is heard in
-- decibels, so @scaleEnvelope 0.5@ lowers a whole part by about 12 dB and
-- keeps its crescendos the same shape.
scaleEnvelope :: Double -> Envelope -> Envelope
scaleEnvelope k (Envelope pts) = envelope [(t, v * k) | (t, v) <- pts]

-- | Music with a loudness curve over all of its voices.
data Swelled a = Swelled Envelope a

swell :: Envelope -> a -> Swelled a
swell = Swelled
