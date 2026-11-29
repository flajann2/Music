{-# LANGUAGE LambdaCase #-}

-- | A small, denotational FRP for composing music.
--
-- Signals are step functions of exact musical 'Time'; events are signals
-- that are 'NoEvent' except at instants. Everything is an 'SF', so music
-- is written with arrow @proc@ notation.
module Music.FRP
  ( -- * Core types
    module Music.FRP.Time
  , module Music.FRP.Event
  , module Music.FRP.Signal
  , module Music.FRP.SF

    -- * Event sources
  , never
  , now
  , at
  , every
  , rhythm
  , discrete

    -- * Event transformers
  , filterE
  , mapMaybeE
  , mergeE
  , takeE
  , once
  , dropE
  , replace
  , cycleE
  , timestamp
  , withNext

    -- * State
  , hold
  , accumHold
  , msumE
  , foldMapE
  , accumE
  , changesE

    -- * Time
  , offset
  , stretch
  , cutoff
  ) where

import Control.Applicative ((<|>))
import Control.Arrow (arr, (>>>))
import Music.FRP.Event
import Music.FRP.SF
import Music.FRP.Signal
import Music.FRP.Time

------------------------------------------------------------------------------
-- Sources

source :: Signal b -> SF a b
source s = SF (const s)

-- | Never fires.
never :: SF a (Event b)
never = source (pure NoEvent)

-- | Fires once, at time 0.
now :: b -> SF a (Event b)
now = at 0

-- | Fires once, at the given time.
at :: Time -> b -> SF a (Event b)
at t b = discrete [(t, b)]

-- | Fires at @0, dt, 2dt, …@ forever. Use 'cutoff' or 'takeE' to end it.
every :: Time -> b -> SF a (Event b)
every dt b
  | dt <= 0 = error "Music.FRP.every: interval must be positive"
  | otherwise = discrete [(fromIntegral k * dt, b) | k <- [0 :: Integer ..]]

-- | Fires once per duration, back to back: @rhythm [1/4, 1/8, 1/8]@ fires
-- at 0, 1/4 and 3/8.
rhythm :: [Time] -> b -> SF a (Event b)
rhythm ds b = discrete [(t, b) | t <- zipWith const (scanl (+) 0 ds) ds]

-- | Fires at each listed time. The list must be sorted; it may be infinite.
discrete :: [(Time, b)] -> SF a (Event b)
discrete = source . fromOccurrences

------------------------------------------------------------------------------
-- Transformers

-- | Keep only the occurrences that satisfy the predicate.
filterE :: (a -> Bool) -> SF (Event a) (Event a)
filterE p = arr $ \e -> e >>= \a -> if p a then Event a else NoEvent

mapMaybeE :: (a -> Maybe b) -> SF (Event a) (Event b)
mapMaybeE f = arr (>>= maybeToEvent . f)

-- | Left-biased merge: when both fire at once, the left one wins.
mergeE :: SF (Event a, Event a) (Event a)
mergeE = arr (uncurry (<|>))

-- | Only the first @n@ occurrences. Works on infinite streams.
takeE :: Int -> SF (Event a) (Event a)
takeE n0 = SF $ \(Signal _ cs) -> Signal NoEvent (go n0 cs)
  where
    go n _ | n <= 0 = []
    go _ [] = []
    go n (c@(Change _ (Event _) _) : cs) = c : go (n - 1) cs
    go n (c : cs) = c : go n cs

once :: SF (Event a) (Event a)
once = takeE 1

-- | Skip the first @n@ occurrences.
dropE :: Int -> SF (Event a) (Event a)
dropE n0 = SF $ \(Signal _ cs) -> Signal NoEvent (go n0 cs)
  where
    go _ [] = []
    go n (Change t (Event x) a : cs)
      | n > 0 = Change t NoEvent a : go (n - 1) cs
      | otherwise = Change t (Event x) a : go n cs
    go n (c : cs) = c : go n cs

-- | Pair each occurrence with the next element of a list. Stops firing
-- when the list runs out.
replace :: [b] -> SF (Event a) (Event (a, b))
replace bs0 = SF $ \(Signal _ cs) -> Signal NoEvent (go bs0 cs)
  where
    go _ [] = []
    go [] _ = []
    go (b : bs) (Change t (Event x) _ : cs) = Change t (Event (x, b)) NoEvent : go bs cs
    go bs (Change t _ _ : cs) = Change t NoEvent NoEvent : go bs cs

-- | Replace each occurrence with the next element of a list, cycling.
cycleE :: [b] -> SF (Event a) (Event b)
cycleE [] = never
cycleE bs = replace (cycle bs) >>> arr (fmap snd)

-- | Tag each occurrence with the time it happens.
timestamp :: SF (Event a) (Event (Time, a))
timestamp = SF $ \(Signal _ cs) ->
  Signal NoEvent [Change t (fmap (t,) i) (fmap (t,) a) | Change t i a <- cs]

-- | Tag each occurrence with the time until the next one (@Nothing@ for the
-- last). This looks into the future, which 'SF' allows.
withNext :: SF (Event a) (Event (a, Maybe Time))
withNext = SF $ \(Signal _ cs) -> Signal NoEvent (go cs)
  where
    go [] = []
    go (Change t (Event x) _ : rest) =
      Change t (Event (x, fmap (subtract t) (nextAt rest))) NoEvent : go rest
    go (Change t _ _ : rest) = Change t NoEvent NoEvent : go rest
    nextAt = \case
      [] -> Nothing
      Change t (Event _) _ : _ -> Just t
      _ : rest -> nextAt rest

------------------------------------------------------------------------------
-- State

-- | Remember the most recent occurrence. At the instant of an occurrence
-- the held value is already the new one, so 'hold' and the event that
-- feeds it agree.
hold :: a -> SF (Event a) a
hold a0 = accumHold a0 (\_ x -> x)

-- | Fold occurrences into a running state.
accumHold :: b -> (b -> a -> b) -> SF (Event a) b
accumHold b0 f = SF $ \(Signal _ cs) -> Signal b0 (go b0 cs)
  where
    go _ [] = []
    go b (Change t (Event x) _ : rest) = let b' = f b x in Change t b' b' : go b' rest
    go b (Change t _ _ : rest) = Change t b b : go b rest

-- | The running '<>' of every occurrence so far (earliest on the left).
msumE :: Monoid a => SF (Event a) a
msumE = accumHold mempty (<>)

foldMapE :: Monoid m => (a -> m) -> SF (Event a) m
foldMapE f = accumHold mempty (\m a -> m <> f a)

-- | Apply each occurring function to a running value, emitting the result.
accumE :: a -> SF (Event (a -> a)) (Event a)
accumE a0 = SF $ \(Signal _ cs) -> Signal NoEvent (go a0 cs)
  where
    go _ [] = []
    go a (Change t (Event f) _ : rest) = let a' = f a in Change t (Event a') NoEvent : go a' rest
    go a (Change t _ _ : rest) = Change t NoEvent NoEvent : go a rest

-- | Fire whenever a step signal changes value.
changesE :: Eq a => SF a (Event a)
changesE = SF $ \(Signal a0 cs) -> Signal NoEvent (go a0 cs)
  where
    go _ [] = []
    go prev (Change t _ a : rest)
      | a /= prev = Change t (Event a) NoEvent : go a rest
      | otherwise = Change t NoEvent NoEvent : go prev rest

------------------------------------------------------------------------------
-- Time

-- | Delay everything by @dt@ (negative values pull it earlier).
offset :: Time -> SF a a
offset dt = SF (shiftS dt)

-- | Play a signal function @r@ times slower: @stretch 2@ doubles all
-- durations, @stretch (1/2)@ halves them.
stretch :: Rational -> SF a b -> SF a b
stretch r (SF f) = SF (scaleS r . f . scaleS (recip r))

-- | Nothing changes at or after this time; event streams stop. This is how
-- to end an infinite piece.
cutoff :: Time -> SF a a
cutoff t = SF (cutS t)
