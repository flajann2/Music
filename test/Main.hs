{-# LANGUAGE Arrows    #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Ex.Chorale
import qualified Ex.DyadExpansion
import qualified Ex.Profundo
import Ex.Tintinnabuli (superior)
import qualified Ex.StarGate
import qualified Ex.Wormhole
import qualified Ex.Zarathustra
import Data.Word (Word8)
import GHC.Float (castFloatToWord32)
import Music
import Music.Deck
import Music.Deck.Client (Design (..))
import Music.Deck.Message
import Music.Render (normalizeWav)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (exitFailure)

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  let check :: (Eq a, Show a) => String -> a -> a -> IO ()
      check name expected actual
        | expected == actual = putStrLn ("ok    " <> name)
        | otherwise = do
            modifyIORef' failures (+ 1)
            putStrLn ("FAIL  " <> name)
            putStrLn ("      expected: " <> show expected)
            putStrLn ("      actual:   " <> show actual)

  -- Pitch --------------------------------------------------------------
  check "diatonic degrees" [0, 2, 4, 5, 7, 9, 11, 12, -1] $
    fmap (noteDegree . applyScale diatonic) [0, 1, 2, 3, 4, 5, 6, 7, -1 :: Note 7]
  check "sharp realises chromatically" (Note 6 0) (applyScale diatonic (sharp 3))
  check "triad within diatonic" majorTriad (triad `within` diatonic)
  check "dorian" [0, 2, 3, 5, 7, 9, 10] (scaleMembers dorian)
  check "first inversion" [2, 4, 7] (scaleMembers (rotateScale 1 triad))
  check "rotation goes down too" [-3, 0, 2] (scaleMembers (rotateScale (-1) triad))
  check "transpose to G major" 7 (noteDegree (applyScale (transposeScale 7 diatonic) 0))
  check "degreeBelow / Above / Nearest of F in C triad" (Note 1 0, Note 2 0, Note 1 0) $
    (degreeBelow triad 3, degreeAbove triad 3, degreeNearest triad 3)
  check "degreeBelow across octaves" (Note (-1) 0) (degreeBelow triad (-1))
  check "clampOctave moves as little as possible" [7, 6, 7, 2] $
    fmap (noteDegree . clampOctave (0, 7)) [7, -1, 14, 9 :: Note 7]
  check "pitch parses names" [0, 15, -36, 13, 10] (fmap noteDegree [pitch "C4", pitch "Eb5", pitch "C1", pitch "C#5", pitch "Bb4"])
  check "noteName" ["C4", "C#4", "B3", "A0"] (fmap noteName [0, 1, -1, fromMidi 21])
  check "tintinnabuli superior voice" [2, 2, 4, 4, 7, 7] $
    fmap (noteDegree . superior) [0, 1, 2, 3, 4, 5 :: Note 7]

  -- Stream Deck --------------------------------------------------------
  check "what a key says is what it means" (fmap Just meanings) (fmap (meaning . command) meanings)
  check "and nothing else means anything" [Nothing, Nothing, Nothing] (fmap meaning ["", "note x", "quit"])
  check "a keyboard has every semitone from middle C, or only the white keys if it is small" ([60 .. 71], [60, 62, 64]) (notesFor 4 12, notesFor 4 3)
  check "no note is too high for MIDI" [120 .. 127] (notesFor 9 12)
  let deck = DeckShape "A1" 5 3 72 True
      mini = DeckShape "B2" 3 2 80 False
      song' name = Ex.Profundo.piece {pieceName = name}
      Design sheets pics = design 4 (fmap song' ["a", "b", "c", "d", "e", "f"]) [deck, mini]
      pads d = [(sheetId s, sheetPads s) | s <- sheets, sheetDeck s == d]
  check "each deck has its scores and a keyboard, on more pages if it is small"
    (["scores", "keys"], ["scores", "scores 2", "keys"]) (fmap fst (pads "A1"), fmap fst (pads "B2"))
  check "a deck of 15 has a whole octave, and every key fits" ([0 .. 14], True)
    ( fmap padKey (concat (lookup "keys" (pads "A1")))
    , and [padKey k < size | (d, size) <- [("A1", 15), ("B2", 6)], (_, ks) <- pads d, k <- ks] )
  check "no key is there twice, and every picture and page exists" (True, True, True)
    ( and [length ks == length (filter (`elem` fmap padKey ks) [0 .. 14]) | s <- sheets, let ks = sheetPads s]
    , and [padPicture f `elem` ("" : fmap pictureName pics) | s <- sheets, k <- sheetPads s, f <- padFaces k]
    , and [i `elem` fmap fst (pads (sheetDeck s)) | s <- sheets, k <- sheetPads s, ToSheet i <- [padNext k]] )
  let xl = keyboardFor 4 8 4
      shapes = [(3, 2), (4, 2), (5, 3), (8, 4), (8, 2), (9, 5)]
      places k = keyDown k : keyUp k : keyScores k : fmap fst (keyNotes k)
      row n = [lookup k (keyNotes xl) | k <- [8 * n .. 8 * n + 7]]
  check "an XL is a piano of two octaves, the lower one nearest to you"
    [ [Nothing, Just 73, Just 75, Nothing, Just 78, Just 80, Just 82, Nothing], fmap Just [72, 74, 76, 77, 79, 81, 83, 84]
    , [Nothing, Just 61, Just 63, Nothing, Just 66, Just 68, Just 70, Nothing], fmap Just [60, 62, 64, 65, 67, 69, 71, 72] ] $
    fmap row [0 .. 3]
  check "on every size of deck, in every octave, each key does one thing and is there" [] $
    [ (o, c, r) | (c, r) <- shapes, o <- [-1 .. 8], let k = keyboardFor o c r
    , any (\x -> x < 0 || x >= c * r || length (filter (== x) (places k)) /= 1) (places k)
        || any (\(_, p) -> p < 0 || p > 127) (keyNotes k) ]
  check "a deck of 15 stays as it was" (Keyboard (zip [0 ..] [60 .. 71]) 12 13 14) (keyboardFor 4 5 3)
  check "the pieces all fit on one page of an XL" ["scores", "keys"] $
    case design 4 (fmap song' ["a", "b", "c", "d", "e", "f"]) [DeckShape "C3" 8 4 96 True] of Design ss _ -> fmap sheetId ss
  check "pieces can be found again, to light their keys" [("A1", "scores", 5), ("B2", "scores 2", 1)] $
    pieceKeys (fmap song' ["a", "b", "c", "d", "e", "f"]) [deck, mini] "f"
  -- The same as PowerDeck.Plugins.Message has it.
  check "PowerDeck's messages are understood" (Right (CommandDown "note 60" "A1" 3 7)) $
    unpack (BS.pack ([0x85, 7, 0x67] <> bytes "note 60" <> [0x62, 0x41, 0x31, 3, 7]))
  check "and ours are what it expects" (BS.pack ([0x82, 3, 0x61] <> bytes "m")) (pack (Resume "m"))

  -- Voice leading ------------------------------------------------------
  let cMajor = chord triad :: Vertical 3 (Note 7)
  check "chord triad" (vec3 0 2 4) cMajor
  check "I to IV moves smoothly (C E G -> C F A)" (vec3 0 3 5) $
    applyVoiceLeading (voiceLead 0 3) cMajor
  check "I to V moves smoothly (C E G -> B D G)" (vec3 (-1) 1 4) $
    applyVoiceLeading (voiceLead 0 4) cMajor
  -- IV (C F A) to V: D G B is smoother (3 steps) than B D G (4 steps).
  check "voice leadings compose in time order" (vec3 1 4 6) $
    applyVoiceLeading (voiceLead 0 3 <> voiceLead 3 4) cMajor
  check "chordStep 1 inverts" (vec3 2 4 7) (applyVoiceLeading (chordStep 1) cMajor)
  check "expand swaps outward" (vec2 (-3) 7) $
    applyVoiceLeading (expand 0 1) (vec2 0 4 :: Vertical 2 (Note 7))
  check "contract undoes expand" (vec2 0 4) $
    applyVoiceLeading (expand 0 1 <> contract 0 1) (vec2 0 4 :: Vertical 2 (Note 7))

  -- FRP ---------------------------------------------------------------
  check "horizontal onsets" [(0, 'a'), (1 / 4, 'b'), (3 / 4, 'c')] $
    events (getHorizontal (hit (1 / 4) 'a' <> hit (1 / 4) 'b' <> rest (1 / 4) <> hit 1 'c'))
  check "hold sees the new value at the instant" [(0, 1), (1, 3)] $
    events $ proc _ -> do
      e <- discrete [(0, 1), (1, 2 :: Int)] -< ()
      s <- msumE <<< arr (fmap Sum) -< e
      returnA -< fmap (\_ -> getSum s) e
  check "takeE on an infinite stream" [0, 1 / 2, 1] $
    fmap fst (events (every (1 / 2) () >>> takeE 3))
  check "cutoff ends a stream" 4 (length (events (every (1 / 4) () >>> cutoff 1)))
  check "withNext looks ahead" [((), Just (1 / 2)), ((), Nothing)] $
    fmap snd (events (discrete [(0, ()), (1 / 2, ())] >>> withNext))
  check "stretch doubles time" [0, 1, 2] $
    fmap fst (events (stretch 2 (every (1 / 2) () >>> takeE 3)))
  check "replace stops when the list runs out" [(0, ('x', 1)), (1, ('x', 2))] $
    events (rhythm [1, 1, 1] 'x' >>> replace [1, 2 :: Int])

  -- Rhythm ------------------------------------------------------------
  check "tortoise 2 is four quarters" [1 / 4, 1 / 4, 1 / 4, 1 / 4] (pulses (tortoise 2))
  check "lfan 2" [1 / 2, 1 / 4, 1 / 4] (pulses (lfan 2))
  check "allShapes 3 count" 2 (length (allShapes 3))
  check "stresses of 4/4" [0, 2, 1, 2] (fmap fst (pulses (stresses time4'4)))
  check "mopping fills the gap" [(0, Span (1 / 4) 'a'), (1 / 4, Span (1 / 4) 'a'), (1 / 2, Span (1 / 2) 'b')] $
    events (discrete [(0, 'a'), (1 / 2, 'b')] >>> mopping 1 (tortoise 1)) & take 3

  -- Pieces ------------------------------------------------------------
  let dyadVoices = toVoices Ex.DyadExpansion.song
  check "dyads: two voices" 2 (length dyadVoices)
  check "dyads: eighths and sixteenths for 8 bars" [64, 128] (fmap length dyadVoices)
  check "dyads: registers respected" True $
    and [all (\p -> p >= 43 && p <= 72) (concatMap soundPitches v) | v <- dyadVoices]
  let choraleVoices = toVoices Ex.Chorale.song
  check "chorale: four voices" 4 (length choraleVoices)
  check "chorale: bass plays the roots (C3 F3 G2 C3 A2 D3 G2 C3)" [48, 53, 43, 48, 45, 50, 43, 48] $
    concatMap soundPitches (head' choraleVoices)

  let zVoices = toVoices Ex.Zarathustra.song
  check "zarathustra: twelve parts, all swelling" (12, 12) (length zVoices, length [() | Just _ <- toExpressions Ex.Zarathustra.song])
  check "zarathustra: trumpet calls C G C three times" [60, 67, 72, 60, 67, 72, 60, 67, 72] $
    [p | s <- concat (take 1 (drop 3 zVoices)), p <- soundPitches s, p `elem` [60, 67, 72], soundDuration s == 1 / 2]
  check "zarathustra: everything ends together at 12 (within a nudge)" True $
    all (\v -> let e = maximum (fmap (\s -> soundOnset s + soundDuration s) v) in e >= 12 && e <= 12 + 1 / 256) zVoices
  check "zarathustra: horns go major then minor, minor then major" [64, 63, 63, 64] $
    [p | s <- concat (take 1 (drop 5 zVoices)), soundOnset s < 7, p <- soundPitches s, p `elem` [63, 64]]
  check "zarathustra: sections play the same chords at the same moments" True $
    let onsets k = [soundOnset s | s <- concat (take 1 (drop k zVoices))]
     in fmap (subtract (1 / 512)) (onsets 5) == onsets 6
  check "zarathustra: asks for a big hall" 110 (case [p | p@Piece {pieceName = "zarathustra"} <- [Ex.Zarathustra.piece]] of
    Piece {pieceReverb = r} : _ -> r
    [] -> 0)

  let sgVoices = toVoices Ex.StarGate.song
  check "stargate: twelve band voices plus three rumble voices" 15 (length sgVoices)
  check "stargate: every voice has a swell" 15 (length [() | Just _ <- toExpressions Ex.StarGate.song])
  let ccs = [(t, ch, v) | (t, ch, Control 11 v) <- schedule defaultConfig Ex.StarGate.song]
  check "stargate: expression starts silent on the organ (ch13) and peaks at 127" (Just 0, 127) $
    (lookup 13 [(ch, v) | (_, ch, v) <- ccs], maximum [v | (_, 13, v) <- ccs])
  check "stargate: expression values stay in MIDI range" True (all (\(_, _, v) -> v >= 0 && v <= 127) ccs)
  check "stargate: rumble sits below C2" True $
    all (< 37) (concatMap soundPitches (concat (drop 12 sgVoices)))
  check "envelope eases between keyframes" (0, 0.5, 1, 1) $
    let e = envelope [(0, 0), (2, 1)] in (sampleEnvelope e 0, sampleEnvelope e 1, sampleEnvelope e 2, sampleEnvelope e 9)
  check "stargate: starts as one pitch" [60] (concatMap soundPitches (take 1 (concat (take 1 sgVoices))))
  check "stargate: voices never overlap themselves" True $
    and [soundOnset a + soundDuration a <= soundOnset b | v <- sgVoices, (a, b) <- zip v (drop 1 v)]
  check "stargate: everything ends by bar 44" True $
    all (\s -> soundOnset s + soundDuration s <= 44) (concat sgVoices)
  check "stargate: the corridor is a tight cluster" True $
    let (_, w) = Ex.StarGate.band 24 in w <= 4

  let pVoices = toVoices Ex.Profundo.song
      basses' = head' pVoices
  check "profundo: seven parts, all swelling" (7, 7) (length pVoices, length [() | Just _ <- toExpressions Ex.Profundo.song])
  check "profundo: every verse takes three bars" [3, 3, 3, 3] (fmap durationH Ex.Profundo.verses)
  check "profundo: deep, with the basses never above D3" (True, True) $
    (all (<= 62) (concatMap soundPitches (concat pVoices)), all (<= 50) (concatMap soundPitches basses'))
  check "profundo: legato, with no gap inside a verse and eight breaths between them" 8 $
    length [() | (a, b) <- zip (take 80 basses') (drop 1 basses'), soundOnset a + soundDuration a < soundOnset b]
  check "profundo: a note never runs into itself" True $
    and [soundOnset a + soundDuration a <= soundOnset b | v <- pVoices, (a, b) <- zip v (drop 1 v), soundPitches a == soundPitches b]
  check "profundo: ends in D major" [38, 45, 50, 54] $
    concatMap soundPitches [last (filter ((< 34) . soundOnset) v) | v <- [pVoices !! 0, pVoices !! 2, pVoices !! 3, pVoices !! 4]]

  let wVoices = toVoices Ex.Wormhole.song
      onsets' = fmap soundOnset (concat (take 1 (drop 3 wVoices)))
      between a b = length (filter (\t -> t >= a && t < b) onsets')
      loudness t = sum [sampleEnvelope e t | Just e <- toExpressions Ex.Wormhole.song]
  check "wormhole: eleven parts, all swelling, none of them on the channel for held notes" (11, 11, True) $
    (length wVoices, length [() | Just _ <- toExpressions Ex.Wormhole.song], 15 `notElem` take 11 channels)
  check "wormhole: thunder comes ever sooner" True $
    let gaps = zipWith (-) (drop 1 Ex.Wormhole.claps) Ex.Wormhole.claps in and (take 10 (zipWith (>=) gaps (drop 1 gaps)))
  check "wormhole: drum strokes close in all the way to the peak" True $
    let counts = [between t (t + 5) | t <- [5, 10, 15, 20]] in and (zipWith (<) counts (drop 1 counts))
  check "wormhole: it grows to the peak, and is silent at the end" (True, 0) $
    (and [loudness a < loudness b | (a, b) <- zip [2, 8, 14, 20] [8, 14, 20, Ex.Wormhole.peak]], loudness Ex.Wormhole.end)
  check "wormhole: everything is over at the end, and no part runs into itself" (True, True) $
    ( all (\s -> soundOnset s + soundDuration s <= Ex.Wormhole.end) (concat wVoices)
    , and [soundOnset a + soundDuration a <= soundOnset b | v <- wVoices, (a, b) <- zip v (drop 1 v)] )
  check "wormhole: its ground is as low as a piano goes, and no higher than C2" (21, True) $
    let ps = concatMap soundPitches (head' wVoices) in (minimum ps, maximum ps <= 36)

  -- MIDI files ---------------------------------------------------------
  check "vlq encodes like the MIDI spec" [[0], [0x7F], [0x81, 0], [0xFF, 0x7F], [0x81, 0x80, 0x80, 0]] $
    fmap vlq [0, 127, 128, 0x3FFF, 0x200000]
  let chorMidi = BL.toStrict (midiFileBytes defaultConfig Ex.Chorale.song)
  check "MIDI header: format 1, tempo track + 4 voices, 480 ticks" (BS.pack ([77, 84, 104, 100, 0, 0, 0, 6, 0, 1, 0, 5, 1, 0xE0])) $
    BS.take 14 chorMidi
  check "MIDI file has one note-on per scheduled pitch" 80 $
    length [() | (_, _, Start s) <- schedule defaultConfig Ex.Chorale.song, _ <- soundPitches s]

  -- Rendering ----------------------------------------------------------
  tmp <- getTemporaryDirectory
  let floatIn = tmp <> "/music-test-float.wav"
      pcmOut = tmp <> "/music-test-pcm.wav"
      samples = [0.5, -0.25, 0.125, -0.5] :: [Float]
      floatWav =
        B.string7 "RIFF" <> B.word32LE (36 + 16) <> B.string7 "WAVE"
          <> B.string7 "fmt " <> B.word32LE 16 <> B.word16LE 3 <> B.word16LE 2
          <> B.word32LE 48000 <> B.word32LE (48000 * 8) <> B.word16LE 8 <> B.word16LE 32
          <> B.string7 "data" <> B.word32LE 16
          <> foldMap (B.word32LE . castFloatToWord32) samples
  BL.writeFile floatIn (B.toLazyByteString floatWav)
  gain <- normalizeWav (-6.0206) floatIn pcmOut
  out <- BS.readFile pcmOut
  let s24 i = let b k = fromIntegral (BS.index out (44 + 3 * i + k)) :: Int
                  v = b 0 + 256 * b 1 + 65536 * b 2
               in if v >= 8388608 then v - 16777216 else v
  check "normalize: peak 0.5 is already at -6 dB, so gain is ~0" 0 (round (gain * 100) :: Int)
  check "normalize: writes 24-bit PCM with the samples in proportion" [4194304, -2097152, 1048576, -4194304] $
    fmap (\i -> round (fromIntegral (s24 i) / 2 :: Double) * 2) [0 .. 3]
  check "normalize: 24-bit header" (1, 24) (BS.index out 20, BS.index out 34)
  mapM_ removeFile [floatIn, pcmOut]

  n <- readIORef failures
  unless (n == 0) $ do
    putStrLn (show n <> " test(s) failed")
    exitFailure
  putStrLn "all tests passed"
  where
    meanings = [PlayPiece "star gate", HoldNote 60, Shift (-1), Shift 1]
    bytes = fmap (fromIntegral . fromEnum) :: String -> [Word8]
    head' (x : _) = x
    head' [] = []

(&) :: a -> (a -> b) -> b
x & f = f x

newtype Sum = Sum {getSum :: Int}

instance Semigroup Sum where
  Sum a <> Sum b = Sum (a + b)

instance Monoid Sum where
  mempty = Sum 0
