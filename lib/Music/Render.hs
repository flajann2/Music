{-# LANGUAGE BangPatterns #-}

-- | Rendering pieces to audio files with FluidSynth.
--
-- FluidSynth renders the MIDI file to a 32-bit float WAV, which cannot
-- clip however loud the music gets. That is then normalised so its peak
-- sits just below full scale and saved as 24-bit PCM, so quiet and loud
-- pieces all come out at a proper level.
module Music.Render
  ( RenderConfig (..)
  , defaultRender
  , renderPiece
  , renderMidi
  , normalizeWav
  ) where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (filterM, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.ByteString.Unsafe (unsafeIndex)
import Data.Bits (shiftL, (.|.))
import Data.Int (Int32)
import Data.Word (Word32)
import GHC.Float (castWord32ToFloat)
import Music.MIDI.File
import Music.Play (Playable, PlayConfig)
import System.Directory (doesFileExist, removeFile)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

data RenderConfig = RenderConfig
  { renderSoundfonts :: [FilePath]
  -- ^ Tried in order; the first that exists is used.
  , renderSampleRate :: Int
  , renderPeakDb :: Double
  -- ^ Where the loudest sample ends up, in dBFS.
  , renderFluidOptions :: [String]
  -- ^ Extra FluidSynth options (reverb and so on).
  }
  deriving (Show)

defaultRender :: RenderConfig
defaultRender =
  RenderConfig
    { renderSoundfonts =
        [ "/usr/share/soundfonts/SGM-V2.01.sf2"
        , "/usr/share/soundfonts/FluidR3_GM.sf2"
        ]
    , renderSampleRate = 48000
    , renderPeakDb = -1
    , renderFluidOptions =
        [ "-o", "synth.reverb.room-size=0.9"
        , "-o", "synth.reverb.width=100"
        , "-o", "synth.reverb.level=0.9"
        ]
    }

-- | Write @base.mid@ and render it to @wav@.
renderPiece :: Playable a => RenderConfig -> PlayConfig -> FilePath -> FilePath -> a -> IO ()
renderPiece rc cfg midiPath wavPath music = do
  writeMidiFile cfg midiPath music
  putStrLn ("Wrote " <> midiPath)
  renderMidi rc midiPath wavPath

-- | Render an existing MIDI file to a normalised 24-bit WAV.
renderMidi :: RenderConfig -> FilePath -> FilePath -> IO ()
renderMidi rc midiPath wavPath = do
  found <- filterM doesFileExist (renderSoundfonts rc)
  sf <- case found of
    sf : _ -> pure sf
    [] ->
      ioError . userError $
        "No soundfont found. Install soundfont-sgm or pass --soundfont FILE.\nLooked for: "
          <> unwords (renderSoundfonts rc)
  let floatPath = wavPath <> ".float.wav"
  putStrLn ("Rendering " <> wavPath <> " with " <> sf <> " ...")
  -- FluidSynth's output (including ALSA's device-probing noise) is only
  -- shown if the render fails.
  r <-
    try . readProcessWithExitCode "fluidsynth"
      ( ["-ni", "-q", "-g", "0.2", "-r", show (renderSampleRate rc), "-o", "audio.file.format=float"]
          <> renderFluidOptions rc
          <> ["-F", floatPath, sf, midiPath]
      )
      $ ""
  case r of
    Left e -> ioError (userError ("Could not run FluidSynth (is it installed?): " <> show (e :: IOException)))
    Right (ExitSuccess, _, _) -> pure ()
    Right (ExitFailure code, out, err) ->
      ioError (userError ("FluidSynth failed (exit " <> show code <> "):\n" <> out <> err))
  gainDb <- normalizeWav (renderPeakDb rc) floatPath wavPath
  removeFile floatPath
  putStrLn
    ( "Wrote " <> wavPath <> " (24-bit, normalised to "
        <> show (renderPeakDb rc) <> " dBFS, gain "
        <> show (fromIntegral (round (gainDb * 10) :: Int) / 10 :: Double) <> " dB)"
    )

-- | Read a 32-bit float WAV, scale it so its peak is at the given dBFS,
-- and write it as 24-bit PCM. Returns the gain applied, in dB.
normalizeWav :: Double -> FilePath -> FilePath -> IO Double
normalizeWav peakDb inPath outPath = do
  bytes <- BS.readFile inPath
  (channels, rate, samples) <- either (throwIO . userError . ((inPath <> ": ") <>)) pure (parseFloatWav bytes)
  let count = BS.length samples `div` 4
      sampleAt i = realToFrac (castWord32ToFloat (le32 samples (4 * i))) :: Double
      peak = peakFrom 0 0
      peakFrom !i !m
        | i >= count = m
        | otherwise = peakFrom (i + 1) (max m (abs (sampleAt i)))
      target = 10 ** (peakDb / 20)
      gain = if peak > 0 then target / peak else 1
      toInt24 x = round (max (-1) (min 1 (x * gain)) * 8388607) :: Int32
      body = foldMap (int24 . toInt24 . sampleAt) [0 .. count - 1]
      dataSize = count * 3
      hdr =
        B.string7 "RIFF" <> w32 (36 + dataSize) <> B.string7 "WAVE"
          <> B.string7 "fmt " <> w32 16 <> w16 1 <> w16 channels <> w32 rate
          <> w32 (rate * channels * 3) <> w16 (channels * 3) <> w16 24
          <> B.string7 "data" <> w32 dataSize
  unless (count > 0) $ ioError (userError (inPath <> ": no audio"))
  BL.writeFile outPath (B.toLazyByteString (hdr <> body))
  pure (20 * logBase 10 gain)
  where
    w32 = B.word32LE . fromIntegral
    w16 = B.word16LE . fromIntegral
    int24 x = B.word8 (fromIntegral x) <> B.word16LE (fromIntegral (x `div` 256))

le32 :: BS.ByteString -> Int -> Word32
le32 bs i =
  fromIntegral (unsafeIndex bs i)
    .|. (fromIntegral (unsafeIndex bs (i + 1)) `shiftL` 8)
    .|. (fromIntegral (unsafeIndex bs (i + 2)) `shiftL` 16)
    .|. (fromIntegral (unsafeIndex bs (i + 3)) `shiftL` 24)

le16 :: BS.ByteString -> Int -> Int
le16 bs i = fromIntegral (unsafeIndex bs i) .|. (fromIntegral (unsafeIndex bs (i + 1)) `shiftL` 8)

-- | Channels, sample rate and the raw sample bytes of a float WAV.
parseFloatWav :: BS.ByteString -> Either String (Int, Int, BS.ByteString)
parseFloatWav bs
  | BS.length bs < 12 || BS.take 4 bs /= tag "RIFF" || BS.take 4 (BS.drop 8 bs) /= tag "WAVE" =
      Left "not a WAV file"
  | otherwise = go 12 Nothing
  where
    tag = BS.pack . fmap (fromIntegral . fromEnum)
    go i fmt
      | i + 8 > BS.length bs = Left "no data chunk"
      | otherwise =
          let cid = BS.take 4 (BS.drop i bs)
              size = fromIntegral (le32 bs (i + 4))
              body = BS.take size (BS.drop (i + 8) bs)
              next = i + 8 + size + (size `mod` 2)
           in if cid == tag "fmt "
                then
                  let format = le16 body 0
                      channels = le16 body 2
                      rate = fromIntegral (le32 body 4)
                      bits = le16 body 14
                      isFloat = format == 3 || (format == 0xFFFE && le16 body 24 == 3)
                   in if isFloat && bits == 32
                        then go next (Just (channels, rate))
                        else Left "expected 32-bit float samples"
                else
                  if cid == tag "data"
                    then case fmt of
                      Just (c, r) -> Right (c, r, body)
                      Nothing -> Left "data before fmt"
                    else go next fmt
