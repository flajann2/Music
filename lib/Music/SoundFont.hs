-- | Reading instruments from a soundfont (@.sf2@).
--
-- A soundfont has recordings of instruments, and says which of them to use
-- for which key, and how to shape them. This finds what sounds for a note.
module Music.SoundFont
  ( SoundFont
  , soundFontPath
  , readSoundFont
  , findSoundFont
  , usualSoundFonts

    -- * Instruments
  , Zone
  , zoneSample
  , zoneLoop
  , instrument
  , zonesFor
  , Tone (..)
  , tone

    -- * Recordings
  , Sample (..)
  , writeSample
  ) where

import Control.Monad (filterM, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as C
import Data.ByteString.Unsafe (unsafeIndex)
import Data.Int (Int16, Int8)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import System.Directory (doesFileExist)
import System.IO

data SoundFont = SoundFont
  { soundFontPath :: FilePath
  , fontWaves :: Integer -- ^ Where in the file the recordings begin
  , fontPresets :: Map.Map (Int, Int) [Zone] -- ^ By bank and program
  }

-- | A recording, in mono. Places are counted in samples; those of the loop
-- from where the recording starts.
data Sample = Sample
  { sampleNumber :: Int
  , sampleStart :: Int -- ^ From the beginning of all of them
  , sampleLength :: Int
  , sampleLoop :: (Int, Int)
  , sampleRate :: Int
  , sampleKey :: Int -- ^ The key that was played for it
  , sampleCents :: Int -- ^ How far to correct that
  }
  deriving (Eq, Show)

-- | A recording together with the keys and velocities it is for, and the rest of
-- what the soundfont says: numbers by the number of their meaning.
data Zone = Zone
  { zoneKeys, zoneVelocities :: (Int, Int)
  , zoneValues :: IntMap.IntMap Int
  , zoneSample :: Sample
  }

-- | What to do with a recording to play one note. Times are in seconds, pitches
-- in semitones.
data Tone = Tone
  { toneSample :: Sample
  , toneRate :: Double -- ^ Samples of the recording in a second
  , toneFrom :: Int
  , toneLoop :: Maybe (Int, Int)
  , toneAmp :: Double
  , tonePan :: Double -- ^ From -1 at the left to 1
  , toneReverb, toneChorus :: Double -- ^ Of its own, from 0 to 1
  , toneEnvelope :: (Double, Double, Double, Double, Double, Double)
  -- ^ Delay, attack, hold, decay, sustain (in dB below the top), release. The
  -- last two times are for a fall of 100 dB.
  , toneCutoff :: Maybe (Double, Double)
  -- ^ Where the low-pass filter is, as a MIDI note, and its resonance in dB
  , toneBend :: (Double, Double, Double, Double, Double, Double)
  -- ^ A second envelope, with its sustain from 0 to 1
  , toneBendPitch, toneBendCutoff :: Double
  , toneVibrato, toneLfo :: (Double, Double) -- ^ Delay, and frequency in Hz
  , toneVibratoPitch, toneLfoPitch, toneLfoCutoff, toneLfoVolume :: Double
  }
  deriving (Show)

------------------------------------------------------------------------------

-- | Where they are on Arch, and on Debian.
usualSoundFonts :: [FilePath]
usualSoundFonts =
  [ "/usr/share/soundfonts/SGM-V2.01.sf2"
  , "/usr/share/soundfonts/FluidR3_GM.sf2"
  , "/usr/share/sounds/sf2/FluidR3_GM.sf2"
  ]

-- | The first of them that exists.
findSoundFont :: [FilePath] -> IO FilePath
findSoundFont paths =
  filterM doesFileExist paths >>= \case
    path : _ -> pure path
    [] ->
      ioError . userError $
        "No soundfont found. Install soundfont-sgm or pass --soundfont FILE.\nLooked for: " <> unwords paths

-- | Reads what it says about the instruments. The recordings stay where they are.
readSoundFont :: FilePath -> IO SoundFont
readSoundFont path = withBinaryFile path ReadMode $ \h -> do
  top <- BS.hGet h 12
  size <- hFileSize h
  unless (BS.take 4 top == C.pack "RIFF" && BS.drop 8 top == C.pack "sfbk") $ bad "not a soundfont"
  let chunks at end
        | at + 8 > end = pure []
        | otherwise = do
            hSeek h AbsoluteSeek at
            hdr <- BS.hGet h 8
            if BS.length hdr < 8 then pure [] else do
              let long = fromIntegral (u32 hdr 4)
              ((BS.take 4 hdr, at + 8, long) :) <$> chunks (at + 8 + long + long `mod` 2) end
  lists <- chunks 12 size
  parts <- concat <$> sequence [chunks (at + 4) (at + long) | (_, at, long) <- lists]
  let find' name = case [(at, long) | (n, at, long) <- parts, n == C.pack name] of
        found : _ -> pure found
        [] -> bad ("has no " <> name)
      table name width = do
        (at, long) <- find' name
        hSeek h AbsoluteSeek at
        bytes <- BS.hGet h (fromIntegral long)
        pure [BS.take width (BS.drop (i * width) bytes) | i <- [0 .. BS.length bytes `div` width - 1]]
      numbered = IntMap.fromList . zip [0 ..]
  (waves, _) <- find' "smpl"
  presetHeaders <- table "phdr" 38
  presetBags <- numbered <$> table "pbag" 4
  presetValues <- numbered <$> table "pgen" 4
  headers <- table "inst" 22
  bags <- numbered <$> table "ibag" 4
  values <- numbered <$> table "igen" 4
  samples <- numbered . zipWith sample [0 ..] <$> table "shdr" 46
  let -- The zones between one header and the next, each with its values.
      zones bagsOf valuesOf this next =
        [ [(u16 g 0, BS.drop 2 g) | i <- [start b .. end b - 1], Just g <- [IntMap.lookup i valuesOf]]
        | b <- [this .. next - 1] ]
        where
          start b = maybe 0 (`u16` 0) (IntMap.lookup b bagsOf)
          end b = start (b + 1)
      instruments = numbered
        [ [ (keys, velocities, numbers, s)
          | (keys, velocities, numbers, Just n) <- withGlobal 53 (zones bags values (u16 a 20) (u16 b 20))
          , Just s <- [IntMap.lookup n samples]
          , sampleLength s > 0 ]
        | (a, b) <- zip headers (drop 1 headers) ]
      presets =
        [ ( (u16 a 22, u16 a 20)
          , [ Zone (narrow keys keys') (narrow vels vels') (together outer inner) s
            | (keys, vels, outer, Just n) <- withGlobal 41 (zones presetBags presetValues (u16 a 24) (u16 b 24))
            , (keys', vels', inner, s) <- IntMap.findWithDefault [] n instruments ] )
        | (a, b) <- zip presetHeaders (drop 1 presetHeaders) ]
  pure SoundFont {soundFontPath = path, fontWaves = waves, fontPresets = Map.fromList (reverse presets)}
  where
    bad :: String -> IO a
    bad why = ioError (userError (path <> ": " <> why))
    narrow (a, b) (c, d) = (max a c, min b d)
    -- An instrument's own values replace the defaults, and a preset's are
    -- added to those.
    together outer inner = IntMap.unionWith (+) (IntMap.union inner defaults) (IntMap.withoutKeys outer fixed)
    fixed = IntMap.keysSet (IntMap.fromList [(k, ()) | k <- [0, 1, 2, 3, 4, 12, 45, 46, 47, 50, 54, 57, 58]])

    sample n b =
      let start = u32 b 20
          rate = u32 b 36
          key = fromIntegral (unsafeIndex b 40)
       in Sample
            { sampleNumber = n
            , sampleStart = start
            , sampleLength = u32 b 24 - start
            , sampleLoop = (u32 b 28 - start, u32 b 32 - start)
            , sampleRate = if rate > 0 then rate else 44100
            , sampleKey = if key > 127 then 60 else key
            , sampleCents = fromIntegral (fromIntegral (unsafeIndex b 41) :: Int8)
            }

-- | Takes zones apart into ranges, numbers and what they lead to, which is in the
-- value of that number. A first zone that leads nowhere holds for all others.
withGlobal :: Int -> [[(Int, BS.ByteString)]] -> [((Int, Int), (Int, Int), IntMap.IntMap Int, Maybe Int)]
withGlobal leads zones = case zones of
  g : more | Nothing <- lookup leads g -> fmap (one g) more
  _ -> fmap (one []) zones
  where
    one global own =
      let range k = maybe (0, 127) (\b -> (byte b 0, byte b 1)) (firstJust (lookup k own) (lookup k global))
          numbers xs = IntMap.fromList [(k, signed b) | (k, b) <- xs, k `notElem` [43, 44, leads]]
       in (range 43, range 44, IntMap.union (numbers own) (numbers global), (`u16` 0) <$> lookup leads own)
    byte b i = fromIntegral (unsafeIndex b i)
    signed b = fromIntegral (fromIntegral (u16 b 0) :: Int16)
    firstJust a b = maybe b Just a

-- | What the values are if the soundfont does not say.
defaults :: IntMap.IntMap Int
defaults =
  IntMap.fromList $
    [(k, -12000) | k <- [21, 23, 25, 26, 27, 28, 30, 33, 34, 35, 36, 38]]
      <> [(8, 13500), (46, -1), (47, -1), (56, 100), (58, -1)]

------------------------------------------------------------------------------

-- | The zones of a General MIDI program, or of the piano if there is no such
-- program.
instrument :: SoundFont -> Int -> [Zone]
instrument font program =
  case [z | bank <- [(0, program), (0, 0)], Just z <- [Map.lookup bank (fontPresets font)]] of
    z : _ -> z
    [] -> []

-- | Those that sound at a velocity.
zonesFor :: Int -> [Zone] -> [Zone]
zonesFor velocity = filter (\z -> velocity `within` zoneVelocities z)

within :: Int -> (Int, Int) -> Bool
within x (a, b) = x >= a && x <= b

-- | The part of its recording that a zone repeats for as long as a note lasts.
zoneLoop :: Zone -> Maybe (Int, Int)
zoneLoop zone
  | odd (value 54) && from >= 0 && to > from && to <= sampleLength s = Just (from, to)
  | otherwise = Nothing
  where
    s = zoneSample zone
    value k = IntMap.findWithDefault 0 k (zoneValues zone)
    from = fst (sampleLoop s) + value 2 + 32768 * value 45
    to = snd (sampleLoop s) + value 3 + 32768 * value 50

-- | What a zone does for a note, if the note is one of its own. The pitch may
-- lie between two keys.
tone :: Int -> Double -> Zone -> Maybe Tone
tone velocity pitch zone
  | round pitch `within` zoneKeys zone = Just Tone
      { toneSample = s
      , toneRate = fromIntegral (sampleRate s) * 2 ** (cents / 1200)
      , toneFrom = offset 0 4
      , toneLoop = zoneLoop zone
      , toneAmp =
          -- Louder by the square of the velocity. A soundfont's attenuation
          -- counts for less than it says, as on the hardware they were made for.
          10 ** (negate (0.4 * number 48) / 200) * (struck / 127) ** 2
      , tonePan = max (-1) (min 1 (number 17 / 500))
      , toneReverb = max 0 (min 1 (number 16 / 1000))
      , toneChorus = max 0 (min 1 (number 15 / 1000))
      , toneEnvelope = (time 33, time 34, scaledTime 35 39, scaledTime 36 40, max 0 (min 100 (number 37 / 10)), time 38)
      , toneCutoff =
          if value 8 >= 13500 && value 11 == 0 && value 10 == 0
            then Nothing
            else Just (number 8 / 100, max 0 (number 9 / 10))
      , toneBend = (time 25, time 26, scaledTime 27 31, scaledTime 28 32, max 0 (min 1 (1 - number 29 / 1000)), time 30)
      , toneBendPitch = number 7 / 100
      , toneBendCutoff = number 11 / 100
      , toneVibrato = (time 23, hertz 24)
      , toneLfo = (time 21, hertz 22)
      , toneVibratoPitch = number 6 / 100
      , toneLfoPitch = number 5 / 100
      , toneLfoCutoff = number 10 / 100
      , toneLfoVolume = number 13 / 10
      }
  | otherwise = Nothing
  where
    s = zoneSample zone
    value k = IntMap.findWithDefault 0 k (zoneValues zone)
    number = fromIntegral . value :: Int -> Double
    offset fine coarse = value fine + 32768 * value coarse
    key = if value 46 >= 0 then number 46 else pitch
    struck = if value 47 > 0 then number 47 else fromIntegral velocity
    root = if value 58 >= 0 then number 58 else fromIntegral (sampleKey s)
    cents = number 56 * (key - root) + 100 * number 51 + number 52 + fromIntegral (sampleCents s)
    seconds c = if c <= -12000 then 0 else min 100 (2 ** (c / 1200))
    time = seconds . number
    -- Shorter for higher keys
    scaledTime k by = seconds (number k + number by * (60 - key))
    hertz k = 8.176 * 2 ** (number k / 1200)

------------------------------------------------------------------------------

-- | Write recordings to files of their own, as WAV, for a synth that reads
-- those. Some silence follows at the end.
--
-- One with a loop goes on with the loop once more after the end of it, and then with the
-- beginning of that. So a synth that repeats the second time round has the right samples
-- on either side of the seam to draw its curves through.
writeSample :: SoundFont -> Sample -> Maybe (Int, Int) -> FilePath -> IO ()
writeSample font s loop path = do
  recorded <- withBinaryFile (soundFontPath font) ReadMode $ \h -> do
    hSeek h AbsoluteSeek (fontWaves font + 2 * fromIntegral (sampleStart s))
    BS.hGet h (2 * sampleLength s)
  let waves = case loop of
        Nothing -> recorded
        Just (from, to) ->
          let again = BS.drop (2 * from) (BS.take (2 * to) recorded)
           in BS.take (2 * to) recorded <> again <> BS.take 64 (mconcat (replicate 32 (BS.take 64 again)))
  withBinaryFile path WriteMode $ \h -> B.hPutBuilder h (header (BS.length waves + silence) <> B.byteString waves <> B.byteString (BS.replicate silence 0))
  where
    silence = 128
    header size =
      B.string7 "RIFF" <> w32 (36 + size) <> B.string7 "WAVE"
        <> B.string7 "fmt " <> w32 16 <> w16 1 <> w16 1 <> w32 (sampleRate s) <> w32 (2 * sampleRate s) <> w16 2 <> w16 16
        <> B.string7 "data" <> w32 size
    w32 = B.word32LE . fromIntegral
    w16 = B.word16LE . fromIntegral

u16, u32 :: BS.ByteString -> Int -> Int
u16 b i = fromIntegral (unsafeIndex b i) + 256 * fromIntegral (unsafeIndex b (i + 1))
u32 b i = u16 b i + 65536 * u16 b (i + 2)
