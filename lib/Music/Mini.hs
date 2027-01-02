{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Writing music as text, in the mini-notation of TidalCycles.
--
-- > "c e g"              three notes in a cycle
-- > "c [e g] ~"          e and g share a step, and then there is a rest
-- > "<c e> g*2"          c and e take turns, and g comes twice
-- > "[c'maj, g6(3,8)]"   a chord, with three notes spread over eight steps
--
-- This was written from what Tidal's documentation says, and none of it is taken from
-- Tidal. As there, @c@ is @c5@, which is middle C. ('pitch' calls that @C4@.)
--
-- A text can be three things. With @OverloadedStrings@, or through 'mini', it is a
-- 'Pattern' that goes round for ever. 'phrase' and 'beats' make one passage of it that
-- can be put between others. 'spell' and 'meter' use it for a list of notes or a rhythm.
module Music.Mini
  ( -- * Patterns
    mini
  , miniOf

    -- * Passages
  , phrase
  , beats
  , phraseOf
  , beatsOf
  , Phrase (..)

    -- * Parts of music
  , spell
  , meter

    -- * Words
  , Written (..)
  , chordNames
  ) where

import Control.Monad (ap, liftM, when)
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.String (IsString (..))
import Music.FRP.Time
import Music.Horizontal
import Music.Internal.Nat
import Music.Pattern
import Music.Pitch
import Music.Rhythm (Meter (Pulse))
import qualified Music.Rhythm as R

------------------------------------------------------------------------------
-- What is written

type Place = Int

data Step
  = Word Place String
  | Rest
  | Group [Line] -- ^ @[a, b]@
  | Choice Place [Line] -- ^ @[a | b]@
  | Turns [Line] -- ^ @\<a b\>@
  | Steps (Maybe Step) [Line] -- ^ @{a b, c d e}%4@
  | Faster Step Step
  | Slower Step Step
  | Spread Step Step (Maybe Step) Step
  | Perhaps Place Double Step

-- | Steps with their weights.
type Line = [(Rational, Step)]

------------------------------------------------------------------------------
-- Reading it

newtype Reader a = Reader {runReader :: [(Place, Char)] -> Either (Maybe Place, String) (a, [(Place, Char)])}

instance Functor Reader where fmap = liftM
instance Applicative Reader where
  pure a = Reader $ \s -> Right (a, s)
  (<*>) = ap
instance Monad Reader where
  Reader f >>= k = Reader $ \s -> f s >>= \(a, s') -> runReader (k a) s'

-- | What comes next, and after that.
peek :: Reader String
peek = Reader $ \s -> Right (fmap snd (take 2 s), s)

place :: Reader Place
place = Reader $ \s -> Right (case s of (i, _) : _ -> i; [] -> maxBound, s)

trouble :: String -> Reader a
trouble why = Reader $ \s -> Left (case s of (i, _) : _ -> Just i; [] -> Nothing, why)

skip :: Int -> Reader ()
skip n = Reader $ \s -> Right ((), drop n s)

while :: (Char -> Bool) -> Reader String
while p = Reader $ \s -> let (a, b) = span (p . snd) s in Right (fmap snd a, b)

spaces :: Reader ()
spaces = () <$ while isSpace

expect :: Char -> Reader ()
expect c = spaces >> peek >>= \case
  c' : _ | c == c' -> skip 1
  _ -> trouble ("expected " <> [c])

-- | Steps up to something that ends them.
line :: Reader Line
line = go [] []
  where
    -- Groups made with dots so far, and the steps since, both backwards.
    go groups steps = spaces >> peek >>= \case
      '.' : after | lonely after -> skip 1 >> go (steps : groups) []
      '_' : _ -> skip 1 >> again (\(w, s) more -> (w + 1, s) : more)
      '!' : _ -> skip 1 >> again (\s more -> s : s : more)
      c : _ | c `elem` ",|]>})" -> pure done
      [] -> pure done
      _ -> do
        s <- step
        new <- changed 1 1 s
        go groups (new <> steps)
      where
        again f = case steps of
          s : more -> go groups (f s more)
          [] -> trouble "there is no step before this"
        done
          | null groups = reverse steps
          | otherwise = [(1, Group [reverse g]) | g <- reverse (steps : groups), not (null g)]
    lonely after = all (\c -> isSpace c || c `elem` ",|]>})") after

-- | What is attached to a step. Gives back as many of it as there shall be.
changed :: Rational -> Int -> Step -> Reader [(Rational, Step)]
changed weight copies s = do
  at' <- place
  peek >>= \case
    '*' : _ -> skip 1 >> amount >>= \n -> changed weight copies (Faster n s)
    '/' : _ -> skip 1 >> amount >>= \n -> changed weight copies (Slower n s)
    '(' : _ -> do
      skip 1
      k <- argument
      expect ','
      n <- argument
      o <- spaces >> peek >>= \case
        ',' : _ -> skip 1 >> Just <$> argument
        _ -> pure Nothing
      expect ')'
      changed weight copies (Spread k n o s)
    '?' : _ -> do
      skip 1
      p <- digits
      changed weight copies (Perhaps at' (maybe 0.5 fromRational (number p)) s)
    '@' : _ -> do
      skip 1
      w <- digits
      case number w of
        Just x | x > 0 -> changed x copies s
        _ -> trouble "expected how long it lasts, such as @3"
    '!' : _ -> do
      skip 1
      n <- while isDigit
      changed weight (if null n then copies + 1 else read n) s
    ':' : _ -> trouble "numbered samples are not known here, only notes"
    c : _ | not (isSpace c), c `notElem` ",|]>})" -> trouble ("did not expect " <> [c])
    _ -> pure (replicate copies (weight, s))
  where
    digits = while (\c -> isDigit c || c == '.')
    argument = (\l -> Group [l]) <$> line
    amount = peek >>= \case
      c : _ | isDigit c || c `elem` "<[{" -> step
      _ -> trouble "expected a number"

step :: Reader Step
step = do
  at' <- place
  peek >>= \case
    '~' : _ -> Rest <$ skip 1
    '[' : _ -> do
      (between, ls) <- skip 1 >> several ']'
      pure (if between == Just '|' then Choice at' ls else Group ls)
    '<' : _ -> Turns <$> (skip 1 >> plain '>')
    '{' : _ -> do
      ls <- skip 1 >> plain '}'
      n <- peek >>= \case
        '%' : _ -> skip 1 >> Just <$> step
        _ -> pure Nothing
      pure (Steps n ls)
    c : after
      | isAlphaNum c || c == '-' && all isDigit after && not (null after) -> Word at' <$> word
      | otherwise -> trouble ("did not expect " <> [c])
    [] -> trouble "expected a step"
  where
    plain end = several end >>= \case
      (Just '|', _) -> trouble "a choice with | goes in [ ]"
      (_, ls) -> pure ls
    word = Reader $ \s ->
      let go (x@(_, c) : more)
            | isAlphaNum c || c `elem` "'#" || (c `elem` ".%-" && following more) = let (a, b) = go more in (x : a, b)
          go rest' = ([], rest')
          following more = case more of (_, d) : _ -> isDigit d; [] -> False
          (w, after) = go s
       in Right (fmap snd w, after)

-- | Lines with either @,@ or @|@ between them, and what it was.
several :: Char -> Reader (Maybe Char, [Line])
several end = go Nothing []
  where
    go between ls = do
      l <- line
      peek >>= \case
        c : _
          | c == end -> (between, reverse (l : ls)) <$ skip 1
          | c `elem` ",|" -> do
              when (maybe False (/= c) between) $ trouble "use either , or | in one pair of brackets"
              skip 1 >> go (Just c) (l : ls)
          | otherwise -> trouble ("expected " <> [end])
        [] -> trouble ("there is no " <> [end] <> " at the end")

-- | All of a text. Lines with commas between them may stand without brackets.
readMini :: String -> Either String Line
readMini text = case runReader whole' (zip [0 ..] text) of
  Right (l, _) -> Right l
  Left (at', why) -> Left (complain text at' why)
  where
    whole' = do
      (between, ls) <- top Nothing []
      pure (case ls of [l] -> l; _ -> [(1, if between == Just '|' then Choice 0 ls else Group ls)])
    top between ls = do
      l <- line
      peek >>= \case
        [] -> pure (between, reverse (l : ls))
        c : _ | c `elem` ",|", maybe True (== c) between -> skip 1 >> top (Just c) (l : ls)
              | otherwise -> trouble ("did not expect " <> [c])

complain :: String -> Maybe Place -> String -> String
complain text at' why = why <> ":\n  " <> fmap (\c -> if isSpace c then ' ' else c) text <> "\n  " <> replicate (fromMaybe (length text) at') ' ' <> "^"

-- | Numbers as in @4@, @-3@, @1.5@ and @3%2@.
number :: String -> Maybe Rational
number = \case
  '-' : more -> negate <$> number more
  s -> case span isDigit s of
    (a@(_ : _), "") -> Just (fromInteger (read a))
    (a@(_ : _), '%' : b) | not (null b), all isDigit b, read b /= (0 :: Integer) -> Just (fromInteger (read a) / fromInteger (read b))
    (a, '.' : b) | not (null (a <> b)), all isDigit b -> Just (fromInteger (read ('0' : a <> b)) / 10 ^ length b)
    _ -> Nothing

------------------------------------------------------------------------------
-- What it means

-- | Needs to know the words. One may stand for several things at once, as a chord does.
meaning :: String -> (String -> Maybe [a]) -> Line -> Either String (Pattern a)
meaning text known = inLine
  where
    inLine l = squeeze <$> traverse (traverse inStep) l

    inStep = \case
      Word at' w -> maybe (Left (complain text (Just at') ("do not know " <> w))) (Right . stack . fmap always) (known w)
      Rest -> Right silence
      Group ls -> stack <$> traverse inLine ls
      Choice seed ls -> oneOf seed <$> traverse inLine ls
      Turns ls -> stack <$> traverse (running (always 1)) ls
      Steps Nothing ls -> stack <$> traverse (running (always (sum (fmap fst (concat (take 1 ls)))))) ls
      Steps (Just n) ls -> numbers n >>= \n' -> stack <$> traverse (running n') ls
      Faster n s -> steered fast <$> numbers n <*> inStep s
      Slower n s -> steered slow <$> numbers n <*> inStep s
      Perhaps seed p s -> sometimes seed p <$> inStep s
      Spread k n o s -> do
        k' <- numbers k
        n' <- numbers n
        o' <- maybe (Right (always 0)) numbers o
        p <- inStep s
        Right (steered (\a -> steered (\b -> steered (\c -> euclid (floor a) (floor b) (floor c)) o') n') k' p)

    -- So many of its steps in each cycle
    running n l = do
      p <- inLine l
      Right (if null l then silence else steered (\x -> fast (x / sum (fmap fst l))) n p)

    numbers = meaning text (fmap pure . number) . pure . (1,)

-- | A pattern, or what is wrong with it.
mini :: Written a => String -> Either String (Pattern a)
mini = miniOf written

-- | With words of your own.
miniOf :: (String -> Maybe [a]) -> String -> Either String (Pattern a)
miniOf known text = readMini text >>= meaning text known

-- | Stops with an error if it makes no sense.
instance Written a => IsString (Pattern a) where
  fromString = orError . mini

orError :: Either String a -> a
orError = either (error . ("mini-notation: " <>)) id

------------------------------------------------------------------------------
-- Passages

-- | What a passage has at each time: one thing, or a list of them that sound together.
class Phrase b where
  type One b
  together :: [One b] -> Maybe b

instance Phrase [a] where
  type One [a] = a
  together = Just

instance Phrase (Note n) where
  type One (Note n) = Note n
  together = single

instance Phrase () where
  type One () = ()
  together _ = Just ()

single :: [a] -> Maybe a
single = \case [a] -> Just a; _ -> Nothing

-- | One cycle that lasts so long.
--
-- > phrase 2 "c e g@2"
phrase :: (Phrase b, Written (One b)) => Time -> String -> Horizontal b
phrase = passage together written . const

-- | One cycle where every step lasts so long.
--
-- > beats (1/8) "c e g@2"
beats :: (Phrase b, Written (One b)) => Time -> String -> Horizontal b
beats = passage together written . (*)

-- | With words of your own, one at a time.
phraseOf, beatsOf :: (String -> Maybe a) -> Time -> String -> Horizontal a
phraseOf known = passage single (fmap pure . known) . const
beatsOf known = passage single (fmap pure . known) . (*)

-- | Given how long it is for the number of its steps.
passage :: ([a] -> Maybe b) -> (String -> Maybe [a]) -> (Rational -> Time) -> String -> Horizontal b
passage join known long text = orError $ do
  l <- readMini text
  p <- meaning text known l
  let size = long (sum (fmap fst l))
      wrong why = Left (why <> ":\n  " <> text)
      go now [] = Right [(size - now, Nothing) | now < size]
      go now some@((t, d, _) : _)
        | t * size < now = wrong "notes overlap, which only a Pattern can do"
        | otherwise =
            let (same, later) = span (\(t', d', _) -> t' == t && d' == d) some
             in case join [a | (_, _, a) <- same] of
                  Nothing -> wrong "only one thing at a time can be here"
                  Just b -> ([(t * size - now, Nothing) | t * size > now] <>) . ((d * size, Just b) :) <$> go ((t + d) * size) later
  Horizontal <$> go 0 (beginnings p (0, 1))

------------------------------------------------------------------------------
-- Parts of music

-- | The things in one cycle, in order.
--
-- > spell "c e g" :: [Note 12]
spell :: Written a => String -> [a]
spell text = [a | (_, _, a) <- beginnings (orError (mini text)) (0, 1)]

-- | A rhythm for 'mopping' and 'layout'. What the steps are called makes no difference,
-- and there can be no rests.
--
-- > meter "x@2 x x"
meter :: String -> Meter Rational
meter text
  | sum ds == 1, not (null ds) = R.Group (fmap Pulse ds)
  | otherwise = error ("mini-notation: a rhythm has to fill its time, one thing after another:\n  " <> text)
  where
    ds = [d | (_, d, ()) <- beginnings (orError (miniOf (const (Just [()])) text)) (0, 1)]

------------------------------------------------------------------------------
-- Words

-- | What can be written as a word.
class Written a where
  written :: String -> Maybe [a]

-- | Degrees of a scale, from 0, such as @-3@. Of the chromatic scale there are names, too:
-- a letter, @s@ or @f@ for sharp and flat, and an octave, as in @ef4@. A chord has more after
-- that: @c'maj@, or @c'maj'5@ with five notes, @c'maj'i1@ in the first inversion, @c'maj'o@
-- open, and @c'maj'd2@ with the second note from the top an octave down.
instance KnownNat n => Written (Note n) where
  written w = case splitOn '\'' w of
    [] -> Nothing
    root : more -> do
      r <- if all (`elem` "-0123456789") root then degree root else named root
      case more of
        [] -> Just [Note r 0]
        name : changes | natInt @n == 12 -> do
          is <- lookup name chordNames
          fmap (\i -> Note (r + i) 0) <$> foldl (\c x -> c >>= voiced x) (Just is) changes
        _ -> Nothing
    where
      degree s = number s >>= \x -> if fromInteger (truncate x) == x then Just (truncate x) else Nothing
      named s
        | natInt @n /= 12 = Nothing
        | otherwise = case s of
            l : rest' | Just base <- lookup l (zip "cdefgab" [0, 2, 4, 5, 7, 9, 11]) ->
              let (accidentals, octave) = span isAccidental rest'
                  shift = sum [if c `elem` "s#" then 1 else -1 | c <- accidentals]
                  from o = base + shift + 12 * (o - 5)
               in if null octave then Just (from 5) else if all isDigit octave then Just (from (read octave)) else Nothing
            _ -> Nothing
      isAccidental c = c `elem` "sf#"

instance Written Int where
  written w = number w >>= \x -> if fromInteger (truncate x) == x then Just [truncate x] else Nothing

-- | Anything will do, for rhythms.
instance Written () where
  written _ = Just [()]

-- | Changes to a chord.
voiced :: String -> [Int] -> Maybe [Int]
voiced change is = case change of
  "o" | a : b : c : more <- is -> Just (sort [a - 12, c - 12] <> (b : more))
  'i' : n | count n -> Just (iterate invert is !! read n)
  'd' : n | count n, k <- length is - read n, k >= 0, k < length is ->
              Just (case splitAt k is of (low, x : high) -> x - 12 : low <> high; _ -> is)
  n | count n -> Just (take (read n) (concat [fmap (+ 12 * o) is | o <- [0 ..]]))
  _ -> Nothing
  where
    count n = not (null n) && all isDigit n
    invert = \case x : more -> more <> [x + 12]; [] -> []

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, _ : b) -> a : splitOn c b
  (a, []) -> [a]

-- | The names of chords, with their notes in semitones above the root.
chordNames :: [(String, [Int])]
chordNames =
  [ (name, is)
  | (names, is) <-
      [ ("major maj M", [0, 4, 7]), ("aug plus sharp5", [0, 4, 8])
      , ("six 6", [0, 4, 7, 9]), ("sixNine six9 sixby9 6by9", [0, 4, 7, 9, 14])
      , ("major7 maj7", [0, 4, 7, 11]), ("major9 maj9", [0, 4, 7, 11, 14]), ("add9", [0, 4, 7, 14])
      , ("major11 maj11", [0, 4, 7, 11, 14, 17]), ("add11", [0, 4, 7, 17])
      , ("major13 maj13", [0, 4, 7, 11, 14, 21]), ("add13", [0, 4, 7, 21])
      , ("dom7", [0, 4, 7, 10]), ("dom9 nine", [0, 4, 7, 10, 14])
      , ("dom11 eleven 11", [0, 4, 7, 10, 14, 17]), ("dom13 thirteen 13", [0, 4, 7, 10, 14, 21])
      , ("sevenFlat5 7f5", [0, 4, 6, 10]), ("sevenSharp5 7s5", [0, 4, 8, 10]), ("sevenFlat9 7f9", [0, 4, 7, 10, 13])
      , ("minor min m", [0, 3, 7]), ("diminished dim", [0, 3, 6]), ("minorSharp5 msharp5 mS5", [0, 3, 8])
      , ("minor6 min6 m6", [0, 3, 7, 9]), ("minorSixNine minor69 min69 minSixNine m69 mSixNine m6by9", [0, 3, 7, 9, 14])
      , ("minor7flat5 minor7f5 min7flat5 min7f5 m7flat5 m7f5", [0, 3, 6, 10])
      , ("minor7 min7 m7", [0, 3, 7, 10]), ("diminished7 dim7", [0, 3, 6, 9])
      , ("minor7sharp5 minor7s5 min7sharp5 min7s5 m7sharp5 m7s5", [0, 3, 8, 10])
      , ("minor7flat9 minor7f9 min7flat9 min7f9 m7flat9 m7f9", [0, 3, 7, 10, 13])
      , ("minor9 min9 m9", [0, 3, 7, 10, 14]), ("minor11 min11 m11", [0, 3, 7, 10, 14, 17]), ("minor13 min13 m13", [0, 3, 7, 10, 14, 21])
      , ("one 1", [0]), ("five 5", [0, 7]), ("sus2", [0, 2, 7]), ("sus4", [0, 5, 7])
      , ("sevenSus2 7sus2", [0, 2, 7, 10]), ("sevenSus4 7sus4", [0, 5, 7, 10]), ("nineSus4 ninesus4 9sus4", [0, 5, 7, 10, 14])
      ]
  , name <- words names
  ]
