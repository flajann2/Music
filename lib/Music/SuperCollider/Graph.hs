-- | Describing synths to SuperCollider.
--
-- SuperCollider's server makes sound from graphs of unit generators. This
-- builds such graphs and writes them in the server's own file format
-- (@SCgf@, version 2), so neither its language nor a library for it is
-- needed.
module Music.SuperCollider.Graph
  ( -- * Building
    Graph
  , Sig (Const)
  , Rate (..)
  , ugen
  , ugens
  , (.+)
  , (.-)
  , (.*)
  , (.>)
  , atLeast
  , atMost
  , squared
  , midiratio
  , midicps

    -- * Envelopes
  , Segment (..)
  , Curve (..)
  , envelopeGen

    -- * Writing
  , synthDefs
  , SynthDef (..)
  ) where

import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.List (elemIndex, nub)
import Data.Maybe (fromMaybe)

-- | How often something is worked out: once, for every block, or for every
-- sample.
data Rate = Once | Control | Audio
  deriving (Eq, Ord, Show, Enum)

-- | A number that stays the same, or an output of a unit generator.
data Sig = Const Double | Out Rate Int Int

instance Num Sig where
  fromInteger = Const . fromInteger
  negate (Const x) = Const (negate x)
  negate _ = error "Music.SuperCollider.Graph: use .- on signals"
  (+) = onlyLiterals
  (*) = onlyLiterals
  abs = id
  signum = id

instance Fractional Sig where
  fromRational = Const . fromRational
  (/) = onlyLiterals

onlyLiterals :: a
onlyLiterals = error "Music.SuperCollider.Graph: signals are combined with .+ .- and .*"

data Unit = Unit String Rate Int Int [Sig] -- name, rate, outputs, special index, inputs

-- | Unit generators in the order they run in.
newtype Graph a = Graph (Int -> [Unit] -> (a, Int, [Unit]))

instance Functor Graph where
  fmap f (Graph g) = Graph $ \n us -> let (a, n', us') = g n us in (f a, n', us')

instance Applicative Graph where
  pure a = Graph (a,,)
  Graph f <*> Graph g = Graph $ \n us ->
    let (h, n', us') = f n us
        (a, n'', us'') = g n' us'
     in (h a, n'', us'')

instance Monad Graph where
  Graph g >>= k = Graph $ \n us ->
    let (a, n', us') = g n us
        Graph h = k a
     in h n' us'

unit :: Int -> String -> Rate -> Int -> [Sig] -> Graph [Sig]
unit special name rate outs ins = Graph $ \n us ->
  ([Out rate n i | i <- [0 .. outs - 1]], n + 1, Unit name rate outs special ins : us)

-- | A unit generator with so many outputs, by its name in SuperCollider.
ugens :: String -> Rate -> Int -> [Sig] -> Graph [Sig]
ugens = unit 0

ugen :: String -> Rate -> [Sig] -> Graph Sig
ugen name rate ins = fromMaybe 0 . firstOf <$> unit 0 name rate 1 ins

firstOf :: [a] -> Maybe a
firstOf xs = case xs of x : _ -> Just x; [] -> Nothing

rateOf :: Sig -> Rate
rateOf = \case Const _ -> Once; Out r _ _ -> r

binary :: Int -> Graph Sig -> Graph Sig -> Graph Sig
binary op ga gb = do
  a <- ga
  b <- gb
  fromMaybe 0 . firstOf <$> unit op "BinaryOpUGen" (max (rateOf a) (rateOf b)) 1 [a, b]

unary :: Int -> Sig -> Graph Sig
unary op a = fromMaybe 0 . firstOf <$> unit op "UnaryOpUGen" (rateOf a) 1 [a]

infixl 6 .+, .-
infixl 7 .*
infix 4 .>

(.+), (.-), (.*), (.>), atLeast, atMost :: Graph Sig -> Graph Sig -> Graph Sig
(.+) = binary 0
(.-) = binary 1
(.*) = binary 2
(.>) = binary 9
atMost = binary 12
atLeast = binary 13

squared, midiratio, midicps :: Sig -> Graph Sig
squared = unary 12
midiratio = unary 19
midicps = unary 17

------------------------------------------------------------------------------

-- | On the way to a level: how long it takes, and the shape of the way.
data Segment = Segment {segmentLevel :: Sig, segmentTime :: Sig, segmentCurve :: Curve}

-- | Straight, or bent: below 0 it moves fast at first, above 0 at the end.
data Curve = Straight | Bent Sig

-- | From 0 through the first segments while the gate is open, and through the
-- others once it closes. Then the action is done, as SuperCollider numbers
-- them: 0 is nothing, 2 frees this synth, 14 its whole group.
envelopeGen :: Rate -> Sig -> Int -> Sig -> [Segment] -> [Segment] -> Graph Sig
envelopeGen rate gate action from held after =
  ugen "EnvGen" rate $
    [gate, 1, 0, 1, int action, from, int (length segments), int (length held), -99]
      <> concatMap one segments
  where
    segments = held <> after
    int = Const . fromIntegral
    one (Segment level time curve) = [level, time] <> case curve of
      Straight -> [1, 0]
      Bent c -> [5, c]

------------------------------------------------------------------------------

-- | A name, the controls with what they are unless told otherwise, and what is
-- made of them.
data SynthDef = SynthDef String [(String, Double)] ((String -> Graph Sig) -> Graph ())

synthDefs :: [SynthDef] -> BL.ByteString
synthDefs defs =
  B.toLazyByteString (B.string7 "SCgf" <> int32 2 <> int16 (length defs) <> foldMap synthDef defs)

synthDef :: SynthDef -> B.Builder
synthDef (SynthDef name controls body) =
  pstring name
    <> int32 (length constants) <> foldMap float constants
    <> int32 (length controls) <> foldMap (float . snd) controls
    <> int32 (length controls) <> fold (zipWith (\i (c, _) -> pstring c <> int32 i) [0 ..] controls)
    <> int32 (length units) <> foldMap one units
    <> int16 0
  where
    Graph build = do
      cs <- ugens "Control" Control (length controls) []
      body (\c -> maybe (error ("no control " <> c <> " in " <> name)) pure (lookup c (zip (fmap fst controls) cs)))
    ((), _, backwards) = build 0 []
    units = reverse backwards
    constants = nub [x | Unit _ _ _ _ ins <- units, Const x <- ins]
    one (Unit u rate outs special ins) =
      pstring u <> int8 (fromEnum rate) <> int32 (length ins) <> int32 outs <> int16 special
        <> foldMap input ins
        <> foldMap (const (int8 (fromEnum rate))) [1 .. outs]
    input = \case
      Const x -> int32 (-1) <> int32 (fromMaybe 0 (elemIndex x constants))
      Out _ u o -> int32 u <> int32 o
    pstring s = int8 (length s) <> B.string7 s
    float = B.floatBE . realToFrac
    fold = mconcat

int8, int16, int32 :: Int -> B.Builder
int8 = B.int8 . fromIntegral
int16 = B.int16BE . fromIntegral
int32 = B.int32BE . fromIntegral
