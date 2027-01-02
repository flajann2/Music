{-# LANGUAGE DataKinds #-}

-- | "Profundo": an original chant for deep voices, all of it legato.
--
-- Every verse has the shape of plainsong. An intonation rises to the
-- reciting tone, that is held for as long as the verse allows, turns once
-- like a voice about to move on, and falls to its cadence. Basses sing the
-- verses alone, low in D minor, and then again with baritones in parallel
-- fifths above them and tenors at the octave. The choir gathers in slow
-- four-part chords, and the last verse sinks back into the drone.
--
-- What makes it sing: each note is held a little into the next one, so
-- there is never a gap inside a verse, and each verse swells and sinks as
-- one breath. Gaps are only where singers would breathe.
module Ex.Profundo
  ( song
  , piece
  , legato
  , verses
  ) where

import Music

------------------------------------------------------------------------------
-- Singing

-- | Hold each note a little into the next. A repeated note is sung again
-- instead, and before a rest there is nothing to hold on to.
legato :: Eq a => Horizontal a -> SF () (Event (Span a))
legato (Horizontal line) = discrete
  [ (t, Span (if joined x next then d + overlap else d) x)
  | ((d, Just x), next, t) <- zip3 line (fmap snd (drop 1 line) <> [Nothing]) onsets
  ]
  where
    onsets = scanl (+) 0 (fmap fst line)
    joined x = maybe False (/= x)
    overlap = 1 / 40

-- | One breath for each stretch of music between rests: it swells to its
-- fullest a third of the way in, and sinks again. Given how loud to begin
-- and how loud to get.
breaths :: Double -> Double -> Horizontal a -> Envelope
breaths low high (Horizontal line) = envelope (go 0 line)
  where
    go t ((d, Nothing) : more) = go (t + d) more
    go t sung@(_ : _) =
      let (breath, more) = span (\(_, x) -> not (null x)) sung
          len = sum (fmap fst breath)
       in [(t, low), (t + len / 3, high), (t + len, low)] <> go (t + len) more
    go _ [] = []

------------------------------------------------------------------------------
-- The chant

-- | D minor, with degree 0 on the D two octaves below the middle of the
-- piano.
key :: Scale 7 12
key = transposeScale (-22) aeolian

-- | How long a verse is, breath included.
verse :: Time
verse = 3

-- | An intonation in eighths, the reciting tone and a cadence in quarters.
chant :: String -> Note 7 -> String -> Horizontal (Note 7)
chant rise tone fall = intonation <> hit held tone <> turn <> cadence
  where
    intonation = beats (1 / 8) rise
    turn = notes (1 / 8) [tone + 1, tone]
    cadence = beats (1 / 4) fall
    held = verse - durationH intonation - durationH turn - durationH cadence

-- | They settle, open, climb, and sink to the lowest notes of all.
verses :: [Horizontal (Note 12)]
verses = fmap (applyScale key) <$>
  [ chant "0 2 3" 4 "3 2 1 0@2 ~"
  , chant "0 2 3" 4 "5 4 2 3@2 ~"
  , chant "2 4 5" 6 "5 4 3 4@2 ~"
  , chant "4 3 1" 2 "1 0 -2 0@2 ~"
  ]

lastVerse :: Horizontal (Note 12)
lastVerse = mconcat (drop 3 verses)

------------------------------------------------------------------------------
-- The choir

-- | Where things begin, in whole notes.
aloneAt, togetherAt, choirAt, homeAt, end :: Time
aloneAt = 2
togetherAt = aloneAt + 4 * verse
choirAt = togetherAt + 4 * verse
homeAt = choirAt + 8
end = homeAt + verse + 3

-- | A chord for each whole note, lowest voice first, ending in D major. The
-- singers breathe in the middle.
chords :: [[Note 12]]
chords = fmap spell
  [ "d3 a3 d4 f4" -- D minor
  , "bf2 bf3 d4 f4" -- B flat
  , "f3 c4 f4 a4" -- F
  , "c3 g3 c4 e4" -- C
  , "g2 bf3 d4 g4" -- G minor
  , "a2 a3 d4 f4" -- D minor over A
  , "a2 a3 cs4 e4" -- A
  , "d3 a3 d4 fs4" -- D major
  ]

-- | One voice of the chords, holding on where its note stays the same.
choirVoice :: Int -> Horizontal (Note 12)
choirVoice i = half (take 4 line) <> half (drop 4 line)
  where
    line = [p | ps <- chords, p <- take 1 (drop i ps)]
    half ps = breathe (horizontalSteps (tied ps))
    tied (p : ps) =
      let (same, others) = span (== p) ps
       in hit (fromIntegral (1 + length same)) p <> tied others
    tied [] = mempty
    breathe held = case reverse held of
      (d, p) : earlier -> Horizontal (reverse earlier <> [(d - 1 / 8, p), (1 / 8, Nothing)])
      [] -> mempty

basses, baritones, tenors, topTenors :: Horizontal (Note 12)
basses =
  rest aloneAt <> mconcat verses <> mconcat verses <> choirVoice 0 <> lastVerse
baritones =
  rest togetherAt <> fmap (+ 7) (mconcat verses) <> choirVoice 1
    <> phrase verse "~ a3"
tenors =
  rest (togetherAt + 2 * verse) <> fmap (+ 12) (mconcat (drop 2 verses)) <> choirVoice 2
topTenors = rest choirAt <> choirVoice 3

-- | The lowest basses hum D and the A below it, silent under the chords.
drone :: Horizontal [Note 12]
drone =
  phrase choirAt "[a2,d3]" <> rest (homeAt - choirAt) <> phrase (end - homeAt) "[a2,d3]"

-- | Contrabasses, felt more than heard.
ground :: Horizontal [Note 12]
ground =
  phrase choirAt "d2" <> notes 1 (fmap (take 1) chords) <> phrase (end - homeAt) "d2"

------------------------------------------------------------------------------

song :: [Swelled (SF () (Event (Span [Note 12])))]
song =
  [ sung 0.5 1 basses
  , sung 0.35 0.7 (rest (1 / 256) <> basses) -- a second row of basses, never quite together
  , sung 0.4 0.8 baritones
  , sung 0.35 0.75 tenors
  , sung 0.4 0.8 topTenors
  , swell (envelope [(0, 0), (2, 1), (togetherAt, 0.75), (choirAt - 1, 0.8), (choirAt, 0), (homeAt, 0), (homeAt + 1, 0.8), (homeAt + verse, 1), (end, 0)])
      (legato drone)
  , swell (envelope [(0, 0), (2, 0.9), (togetherAt, 0.75), (choirAt + 4, 1), (homeAt, 0.9), (homeAt + verse, 0.9), (end, 0)])
      (legato ground)
  ]
  where
    sung low high part = swell (breaths low high part) (legato (fmap pure part))

piece :: Piece
piece =
  Piece
    { pieceName = "profundo"
    , pieceDescription = "Original legato chant for deep voices: solo basses, fifths, slow chords, a hummed drone"
    , pieceTempo = 56
    , piecePrograms =
        [ 52 -- choir aahs
        , 53 -- voice oohs
        , 52
        , 52
        , 53
        , 53 -- the hum
        , 43 -- contrabass
        ]
    , pieceVelocity = 84
    , pieceReverb = 115
    , pieceMusic = song
    }
