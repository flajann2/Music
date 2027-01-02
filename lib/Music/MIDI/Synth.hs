-- | Playing on anything that listens to MIDI: FluidSynth, TiMidity, VCV
-- Rack, hardware.
module Music.MIDI.Synth
  ( withMidi
  , channels
  , keysChannel

    -- * Ports
  , choosePort
  , showPorts
  ) where

import Control.Concurrent.MVar
import Control.Exception
import Control.Monad (forM_)
import Data.Char (toLower)
import Data.IORef
import Data.List (isInfixOf, sortOn)
import qualified Data.IntMap.Strict as IntMap
import Music.MIDI.ALSA
import Music.Synth
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)

-- | Channels for voices: 0–15, skipping 9 (General MIDI drums).
channels :: [Int]
channels = cycle ([0 .. 8] <> [10 .. 15])

-- | The channel for notes held by hand. Pieces take channels from the
-- bottom, so most leave this one free.
keysChannel :: Int
keysChannel = 15

-- | Connect to a port: @"client:port"@, part of a name, or 'Nothing' to have
-- one chosen.
withMidi :: Maybe String -> (Synth -> IO a) -> IO a
withMidi want act = withOutput "haskell-music" $ \out -> do
  port <- either (ioError . userError) pure . choosePort want =<< listPorts out
  connectTo out port
  connected <- newIORef port
  lock <- newMVar () -- a piece and the keys may play at once
  playing <- newIORef IntMap.empty -- the program a piece has on each channel
  let send status d1 d2 = withMVar lock $ \_ -> sendShort out status d1 d2
      key = round :: Double -> Int
  act Synth
    { synthName =
        printf "%d:%d (%s / %s)" (portClient port) (portNumber port) (portClientName port) (portName port)
    , synthAhead = 0
    , synthPiece = \setup -> do
        let used = zip (take 15 channels) (setupPrograms setup)
            channel v = channels !! v
        writeIORef playing (IntMap.fromList used)
        forM_ used $ \(ch, program) -> do
          send (0xC0 + ch) program 0
          send (0xB0 + ch) 11 127 -- expression full until a swell says otherwise
          send (0xB0 + ch) 91 (clamp (setupReverb setup))
        held <- newHeld
        let off ch p = send (0x80 + ch) p 0
            stop = do
              writeIORef playing IntMap.empty
              releaseAll held >>= mapM_ (\((ch, p), ()) -> off ch p)
              forM_ used $ \(ch, _) -> do
                send (0xB0 + ch) 123 0 -- all notes off
                send (0xB0 + ch) 64 0 -- sustain pedal up
                send (0xB0 + ch) 11 127 -- expression back to full
        pure Part
          { partOn = \_ v k -> do
              let (ch, p) = (channel v, key k)
              press held (ch, p) () >>= mapM_ (\() -> off ch p)
              send (0x90 + ch) p (clamp (setupVelocity setup))
          , partOff = \_ v k -> do
              let (ch, p) = (channel v, key k)
              release held (ch, p) >>= mapM_ (\() -> off ch p)
          , partLevel = \_ v x -> send (0xB0 + channel v) 11 (clamp (round (127 * x)))
          , partFinish = const stop
          , partStop = stop
          }
    , synthKeys = \setup -> do
        held <- newHeld
        let off p = send (0x80 + keysChannel) p 0
        pure Part
          { partOn = \_ _ k -> do
              -- An instrument counts for the notes that start after it is
              -- chosen. So one channel can serve both us and a piece, if we
              -- put its own back.
              let choose n = send (0xC0 + keysChannel) n 0
              theirs <- IntMap.lookup keysChannel <$> readIORef playing
              mapM_ choose (take 1 (setupPrograms setup))
              _ <- press held (key k) ()
              send (0x90 + keysChannel) (key k) (clamp (setupVelocity setup))
              mapM_ choose theirs
          , partOff = \_ _ k -> releaseFully held (key k) >> off (key k)
          , partLevel = \_ _ _ -> pure ()
          , partFinish = \_ -> releaseAll held >>= mapM_ (off . fst)
          , partStop = releaseAll held >>= mapM_ (off . fst)
          }
    , synthRefresh = withMVar lock $ \_ -> reconnect want out connected
    }
  where
    clamp = max 0 . min 127
    releaseFully held k = release held k >>= maybe (pure ()) pure

-- | A synth that restarts forgets who was connected to it, and may come back
-- under another number. Says whether it had: this does nothing when the
-- connection still stands.
reconnect :: Maybe String -> Output -> IORef MidiPort -> IO Bool
reconnect want out synth = do
  ports <- listPorts out
  before <- readIORef synth
  let still = filter (== before) ports
  case still of
    -- Refused if it still stands.
    port : _ -> either (\e -> const False (e :: IOException)) (const True) <$> try (connectTo out port)
    [] -> case choosePort want ports of
      Left why -> False <$ hPutStrLn stderr why
      Right port -> try (connectTo out port) >>= \case
        Left e -> False <$ hPutStrLn stderr (displayException (e :: IOException))
        Right () -> True <$ writeIORef synth port

-- | Pick the port to play on.
choosePort :: Maybe String -> [MidiPort] -> Either String MidiPort
choosePort want ports = case want of
  Just spec
    | (c, ':' : n) <- break (== ':') spec
    , [(c', "")] <- reads c
    , [(n', "")] <- reads n ->
        case filter (\p -> portClient p == c' && portNumber p == n') ports of
          p : _ -> Right p
          [] -> Left ("No MIDI port " <> spec <> ".\n" <> portHelp ports)
    | otherwise -> case filter (matches spec) ports of
        p : _ -> Right p
        [] -> Left ("No MIDI port matching " <> show spec <> ".\n" <> portHelp ports)
  Nothing ->
    case sortOn rank (filter (not . isThrough) ports) of
      p : _ -> Right p
      [] -> Left ("No synthesizer found.\n" <> portHelp ports)
  where
    lower = fmap toLower
    matches spec p = lower spec `isInfixOf` lower (portClientName p <> " " <> portName p)
    isThrough p = "through" `isInfixOf` lower (portClientName p <> portName p)
    rank p =
      length
        ( takeWhile
            (\k -> not (k `isInfixOf` lower (portClientName p <> " " <> portName p)))
            ["fluid", "timidity", "synth", "midi"]
        )

portHelp :: [MidiPort] -> String
portHelp ports =
  unlines $
    [ "Start a synth first, for example:"
    , "  fluidsynth -a pipewire -m alsa_seq -is /usr/share/soundfonts/FluidR3_GM.sf2"
    , "or pick a port with --port. Available ports:"
    ]
      <> (if null ports then ["  (none)"] else fmap describePort ports)

describePort :: MidiPort -> String
describePort p =
  printf "  %3d:%-2d  %-28s %s" (portClient p) (portNumber p) (portClientName p) (portName p)

-- | Print every port that accepts MIDI.
showPorts :: IO ()
showPorts = withOutput "haskell-music-ports" $ \out -> do
  ports <- listPorts out
  if null ports
    then putStrLn "No MIDI ports found. Is a synth running?"
    else mapM_ (putStrLn . describePort) ports
