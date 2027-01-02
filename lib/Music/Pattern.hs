-- | Music that goes round in cycles.
--
-- A 'Pattern' says what happens in any stretch of time it is asked about. It has no
-- end, and a cycle of it lasts a whole note. So it suits what loops and shifts, where
-- "Music.Horizontal" suits what goes from a beginning to an end. Both become notes in
-- the same way, and can play together.
--
-- Most patterns are written as text: see "Music.Mini".
module Music.Pattern
  ( Pattern (..)
  , Happening (..)
  , Stretch

    -- * Making them
  , always
  , silence
  , stack
  , squeeze
  , fast
  , slow
  , euclid
  , steered

    -- * Chance
  , sometimes
  , oneOf

    -- * Taking them apart
  , beginnings

    -- * Playing them
  , Cycles (..)
  , cycles
  ) where

import Data.Bits (shiftR, xor)
import Data.List (sortOn)
import Data.Ratio (denominator, numerator)
import Data.Word (Word64)
import Music.FRP.Time
import Music.Play

-- | From one time up to another.
type Stretch = (Time, Time)

-- | Something in a pattern: when it is as a whole, how much of that is in the stretch
-- asked about, and what it is.
data Happening a = Happening
  { whole :: Stretch
  , part :: Stretch
  , what :: a
  }
  deriving (Eq, Show, Functor)

-- | What happens in a stretch of time.
newtype Pattern a = Pattern {during :: Stretch -> [Happening a]}
  deriving (Functor)

-- | Asks for each cycle by itself, with its number.
byCycle :: (Integer -> Stretch -> [Happening a]) -> Pattern a
byCycle f = Pattern go
  where
    go (from, to)
      | from >= to = []
      | otherwise =
          let n = floor from
              next = min to (fromIntegral n + 1)
           in f n (from, next) <> go (next, to)

-- | The same thing once in every cycle, for all of it.
always :: a -> Pattern a
always a = byCycle $ \n within -> [Happening (fromIntegral n, fromIntegral n + 1) within a]

silence :: Pattern a
silence = Pattern (const [])

-- | All at once.
stack :: [Pattern a] -> Pattern a
stack ps = Pattern $ \within -> concatMap (`during` within) ps

-- | Change the time a pattern runs in: where to ask it, and where its answers go.
warp :: (Time -> Time) -> (Time -> Time) -> Pattern a -> Stretch -> [Happening a]
warp ask answer p (from, to) =
  [Happening (both answer w) (both answer q) a | Happening w q a <- during p (ask from, ask to)]
  where
    both f (a, b) = (f a, f b)

-- | So many times as fast. Nothing happens at speeds of 0 and less.
fast, slow :: Rational -> Pattern a -> Pattern a
fast r p
  | r <= 0 = silence
  | r == 1 = p
  | otherwise = Pattern (warp (* r) (/ r) p)
slow r p
  | r <= 0 = silence
  | otherwise = fast (recip r) p

-- | One after the other within every cycle, each taking a share of it by its weight. In
-- the third cycle, we hear the third cycle of each.
squeeze :: [(Rational, Pattern a)] -> Pattern a
squeeze steps = byCycle $ \n (from, to) ->
  let start = fromIntegral n
   in concat
        [ warp (\t -> start + (t - start - a) / (b - a)) (\t -> start + a + (t - start) * (b - a)) p (max from (start + a), min to (start + b))
        | ((_, p), a, b) <- zip3 weighted places (drop 1 places)
        , max from (start + a) < min to (start + b)
        ]
  where
    weighted = filter ((> 0) . fst) steps
    total = sum (fmap fst weighted)
    places = scanl (+) 0 (fmap ((/ total) . fst) weighted)

-- | So many beats spread as evenly as possible over so many steps, begun some steps
-- later. With fewer than no beats, it plays where those would not be.
euclid :: Int -> Int -> Int -> Pattern a -> Pattern a
euclid beats steps late p
  | steps <= 0 = silence
  | otherwise = squeeze [(1, if hit then p else silence) | hit <- turned]
  where
    even' = spread (min steps (abs beats)) steps
    placed = if beats < 0 then fmap not even' else even'
    turned = take steps (drop (late `mod` steps) (cycle placed))

-- | Bjorklund's algorithm: pair off what there is more than one of, until there is not.
spread :: Int -> Int -> [Bool]
spread beats steps = go (replicate beats [True]) (replicate (steps - beats) [False])
  where
    go as bs
      | length bs <= 1 || null as = concat (as <> bs)
      | otherwise =
          let n = min (length as) (length bs)
           in go (zipWith (<>) as bs) (drop n as <> drop n bs)

-- | Have one pattern say how another is to be changed, for as long as each thing in
-- it lasts.
steered :: (b -> Pattern a -> Pattern a) -> Pattern b -> Pattern a -> Pattern a
steered change by p = Pattern $ \within ->
  concat [during (change b p) q | Happening _ q b <- during by within]

------------------------------------------------------------------------------
-- Chance

-- | Leave things out with a probability. It is the same things each time the music is
-- played. A different number leaves out others.
sometimes :: Int -> Double -> Pattern a -> Pattern a
sometimes seed p (Pattern f) = Pattern (filter (\h -> dice seed (fst (whole h)) >= p) . f)

-- | One of them in each cycle, any as likely as the others.
oneOf :: Int -> [Pattern a] -> Pattern a
oneOf _ [] = silence
oneOf seed ps = byCycle $ \n ->
  during (ps !! min (length ps - 1) (floor (dice seed (fromIntegral n) * fromIntegral (length ps))))

-- | A number from 0 up to 1 that belongs to a time.
dice :: Int -> Time -> Double
dice seed t = fromIntegral (mixed `shiftR` 11) / 9007199254740992
  where
    mixed = foldl (\h x -> mix (h `xor` x)) (mix (fromIntegral seed)) [fromIntegral (numerator t), fromIntegral (denominator t)]
    -- The finisher of SplitMix64
    mix :: Word64 -> Word64
    mix x0 =
      let x1 = x0 + 0x9E3779B97F4A7C15
          x2 = (x1 `xor` (x1 `shiftR` 30)) * 0xBF58476D1CE4E5B9
          x3 = (x2 `xor` (x2 `shiftR` 27)) * 0x94D049BB133111EB
       in x3 `xor` (x3 `shiftR` 31)

------------------------------------------------------------------------------

-- | What begins in a stretch, in order, with how long it lasts.
beginnings :: Pattern a -> Stretch -> [(Time, Time, a)]
beginnings p within =
  sortOn (\(t, _, _) -> t) [(a, b - a, x) | Happening (a, b) (q, _) x <- during p within, a == q]

-- | Goes on for ever. Use 'cycles', or @--until@.
instance ToPitches a => Playable (Pattern a) where
  toVoices p = [concatMap (soundings p) [0 ..]]

-- | So many cycles of a pattern.
data Cycles a = Cycles Int (Pattern a)

cycles :: Int -> Pattern a -> Cycles a
cycles = Cycles

instance ToPitches a => Playable (Cycles a) where
  toVoices (Cycles n p) = [concatMap (soundings p) [0 .. fromIntegral n - 1]]

-- | There is always something, if only without notes. Else a player would look for the
-- next note of a silent pattern for ever, with all others waiting.
soundings :: ToPitches a => Pattern a -> Integer -> [Sounding]
soundings p n = case beginnings p (fromIntegral n, fromIntegral n + 1) of
  [] -> [Sounding (fromIntegral n) 1 []]
  some -> [Sounding t d (toPitches a) | (t, d, a) <- some]
