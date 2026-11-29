{-# LANGUAGE DataKinds                 #-}
{-# LANGUAGE ExistentialQuantification #-}

-- | Playing music in real time over MIDI.
module Music.Play
  ( -- * Playing
    play
  , playWith
  , PlayConfig (..)
  , defaultConfig
  , printNotes

    -- * What can be played
  , Playable (..)
  , ToPitches (..)
  , Sounding (..)
  , Piece (..)

    -- * Ports
  , MidiPort (..)
  , showPorts
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (forM_, unless, when)
import Data.Char (toLower)
import Data.IORef
import Data.List (isInfixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ratio (denominator, numerator)
import qualified Data.Set as Set
import GHC.Clock (getMonotonicTime)
import Music.FRP
import Music.Horizontal
import Music.Internal.Nat
import Music.MIDI.ALSA
import Music.Pitch
import Music.Span
import Music.Vertical
import Text.Printf (printf)

------------------------------------------------------------------------------
-- What can be played

-- | Anything that becomes MIDI note numbers.
class ToPitches a where
  toPitches :: a -> [Int]

-- | Chromatic notes; @0@ is middle C.
instance ToPitches (Note 12) where
  toPitches n = [midiNote n]

-- | Diatonic notes, realised in C major. Map through a scale yourself
-- (@fmap (applyScale aeolian)@) for other keys.
instance ToPitches (Note 7) where
  toPitches = toPitches . applyScale diatonic

-- | Raw MIDI note numbers.
instance ToPitches Int where
  toPitches n = [n]

-- | A chord: all voices sound together.
instance ToPitches a => ToPitches (Vertical v a) where
  toPitches = concatMap toPitches

instance ToPitches a => ToPitches [a] where
  toPitches = concatMap toPitches

instance ToPitches a => ToPitches (Maybe a) where
  toPitches = maybe [] toPitches

-- | One note or chord: when it starts, how long it lasts, which pitches.
data Sounding = Sounding
  { soundOnset :: Time
  , soundDuration :: Time
  , soundPitches :: [Int]
  }
  deriving (Eq, Show)

-- | Music that can be played: a list of voices, each a time-ordered
-- (possibly infinite) stream of soundings. Each voice gets its own MIDI
-- channel.
class Playable a where
  toVoices :: a -> [[Sounding]]

instance ToPitches a => Playable (SF () (Event (Span a))) where
  toVoices sf = [[Sounding t d (toPitches a) | (t, Span d a) <- events sf]]

-- | Several voices computed together: one channel per voice.
instance (KnownNat v, ToPitches a) => Playable (SF () (Vertical v (Event (Span a)))) where
  toVoices = toVoices . toV

instance ToPitches a => Playable (Horizontal a) where
  toVoices h = toVoices (horizontal h :: SF () (Event (Span a)))

instance Playable a => Playable (Vertical v a) where
  toVoices = concatMap toVoices

instance Playable a => Playable [a] where
  toVoices = concatMap toVoices

-- | A named piece, ready for the command line.
data Piece = forall a. Playable a => Piece
  { pieceName :: String
  , pieceDescription :: String
  , pieceTempo :: Double
  -- ^ Quarter notes per minute.
  , piecePrograms :: [Int]
  -- ^ General MIDI program per voice (0 = piano); missing voices use the
  -- last one given.
  , pieceMusic :: a
  }

------------------------------------------------------------------------------
-- Configuration

data PlayConfig = PlayConfig
  { cfgTempo :: Double
  -- ^ Quarter notes per minute.
  , cfgPort :: Maybe String
  -- ^ Where to send MIDI: @"client:port"@ or part of a port's name
  -- (case-insensitive). 'Nothing' picks a synth automatically.
  , cfgVelocity :: Int
  , cfgPrograms :: [Int]
  -- ^ General MIDI program per voice.
  , cfgUntil :: Maybe Time
  -- ^ Stop starting new notes at this time (whole notes). Needed for
  -- infinite pieces.
  }
  deriving (Show)

defaultConfig :: PlayConfig
defaultConfig =
  PlayConfig
    { cfgTempo = 120
    , cfgPort = Nothing
    , cfgVelocity = 90
    , cfgPrograms = []
    , cfgUntil = Nothing
    }

------------------------------------------------------------------------------
-- Playing

play :: Playable a => a -> IO ()
play = playWith defaultConfig

-- | Channels for voices: 0–15, skipping 9 (General MIDI drums).
channels :: [Int]
channels = cycle ([0 .. 8] <> [10 .. 15])

-- | Every note-on, merged across voices in time order.
schedule :: Playable a => PlayConfig -> a -> [(Time, Int, Sounding)]
schedule cfg music =
  limit $ mergeAll [[(soundOnset s, ch, s) | s <- v] | (ch, v) <- zip channels (toVoices music)]
  where
    limit = maybe id (\t -> takeWhile (\(t', _, _) -> t' < t)) (cfgUntil cfg)
    mergeAll = foldr merge []
    merge xs [] = xs
    merge [] ys = ys
    merge xa@(x@(tx, _, _) : xs) ya@(y@(ty, _, _) : ys)
      | tx <= ty = x : merge xs ya
      | otherwise = y : merge xa ys

-- | Play in real time. Ctrl-C stops cleanly (all notes off).
playWith :: Playable a => PlayConfig -> a -> IO ()
playWith cfg music = withOutput "haskell-music" $ \out -> do
  ports <- listPorts out
  port <- either (ioError . userError) pure (choosePort (cfgPort cfg) ports)
  connectTo out port
  printf "Playing on %d:%d (%s / %s) at %.0f bpm. Ctrl-C to stop.\n"
    (portClient port) (portNumber port) (portClientName port) (portName port) (cfgTempo cfg)

  let nVoices = length (toVoices music)
      used = take nVoices channels
      programs = take nVoices (extend (cfgPrograms cfg))
  forM_ (zip used programs) $ \(ch, prog) -> sendShort out (0xC0 + ch) prog 0

  -- (channel, pitch) -> how many overlapping notes are holding it down.
  active <- newIORef (Map.empty :: Map.Map (Int, Int) Int)
  start <- getMonotonicTime
  let secondsPerWhole = 240 / cfgTempo cfg
      clock t = start + fromRational t * secondsPerWhole
      waitFor t = do
        dt <- subtract (clock t) <$> getMonotonicTime
        when (dt < 0) $ threadDelay (ceiling (negate dt * 1e6))

      noteOn ch p = do
        held <- Map.findWithDefault 0 (ch, p) <$> readIORef active
        when (held > 0) $ sendShort out (0x80 + ch) p 0 -- re-strike
        sendShort out (0x90 + ch) p (cfgVelocity cfg)
        modifyIORef' active (Map.insertWith (+) (ch, p) 1)

      noteOff ch p = do
        held <- Map.findWithDefault 0 (ch, p) <$> readIORef active
        if held <= 1
          then do
            sendShort out (0x80 + ch) p 0
            modifyIORef' active (Map.delete (ch, p))
          else modifyIORef' active (Map.insert (ch, p) (held - 1))

      -- Pending note-offs, keyed by (time, sequence number) so equal
      -- times stay distinct.
      loop :: Int -> Set.Set (Time, Int, Int, Int) -> [(Time, Int, Sounding)] -> IO ()
      loop n offs ons = case Set.minView offs of
        -- Note-offs go first when due, so a repeated pitch is re-struck.
        Just ((toff, _, ch, p), offs')
          | all (\(ton, _, _) -> toff <= ton) (take 1 ons) -> do
              waitFor toff
              noteOff ch p
              loop n offs' ons
        _ -> case ons of
          [] -> pure ()
          (ton, ch, s) : later -> do
            waitFor ton
            let ps = filter (\p -> p >= 0 && p <= 127) (soundPitches s)
            mapM_ (noteOn ch) ps
            let offs' =
                  foldr Set.insert offs
                    [(ton + soundDuration s, n + i, ch, p) | (i, p) <- zip [0 ..] ps]
            loop (n + length ps) offs' later

      allOff = do
        held <- Map.keys <$> readIORef active
        forM_ held $ \(ch, p) -> sendShort out (0x80 + ch) p 0
        forM_ used $ \ch -> do
          sendShort out (0xB0 + ch) 123 0 -- all notes off
          sendShort out (0xB0 + ch) 64 0 -- sustain pedal up

  loop 0 Set.empty (schedule cfg music) `finally` allOff
  where
    extend ps = ps <> repeat (foldl (\_ p -> p) 0 ps)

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

-- | Print the notes instead of playing them (no MIDI needed). Stops after
-- 'cfgUntil', or after 400 notes for pieces that never end.
printNotes :: Playable a => PlayConfig -> a -> IO ()
printNotes cfg music = do
  let ns = schedule cfg music
      shown = maybe (take 400) (const id) (cfgUntil cfg) ns
  forM_ shown $ \(t, ch, s) ->
    printf "%9s  ch%-2d  %-8s  %s\n"
      (showTime t) ch (showTime (soundDuration s))
      (unwords (fmap (noteName . fromMidi) (soundPitches s)))
  unless (null (drop (length shown) ns)) $
    putStrLn "… (truncated; use --until)"
  where
    showTime :: Time -> String
    showTime r
      | denominator r == 1 = show (numerator r)
      | otherwise = show (numerator r) <> "/" <> show (denominator r)
