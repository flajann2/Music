{-# LANGUAGE DataKinds                 #-}
{-# LANGUAGE ExistentialQuantification #-}

-- | Playing music in real time.
module Music.Play
  ( -- * Playing
    play
  , playWith
  , playOn
  , PlayConfig (..)
  , SynthChoice (..)
  , defaultConfig
  , configFor
  , printNotes
  , schedule
  , Action (..)
  , channels
  , programsFor
  , withSynth
  , setupFor
  , perform

    -- * What can be played
  , Playable (..)
  , ToPitches (..)
  , Sounding (..)
  , Piece (..)

    -- * Ports
  , MidiPort (..)
  , showPorts
  , choosePort
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (onException)
import Control.Monad (forM_, unless, when)
import Data.Ratio (denominator, numerator)
import qualified Data.Set as Set
import GHC.Clock (getMonotonicTime)
import Music.Dynamics
import Music.FRP
import Music.Horizontal
import Music.Internal.Nat
import Music.MIDI.ALSA (MidiPort (..))
import Music.MIDI.Synth
import Music.Pitch
import Music.Span
import Music.SuperCollider (withSuperCollider)
import Music.Synth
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
-- (possibly infinite) stream of soundings. Each voice has its own
-- instrument and loudness.
class Playable a where
  toVoices :: a -> [[Sounding]]

  -- | A loudness curve for each voice, if it has one ('swell').
  toExpressions :: a -> [Maybe Envelope]
  toExpressions = fmap (const Nothing) . toVoices

instance ToPitches a => Playable (SF () (Event (Span a))) where
  toVoices sf = [[Sounding t d (toPitches a) | (t, Span d a) <- events sf]]

-- | Several voices computed together: one channel per voice.
instance (KnownNat v, ToPitches a) => Playable (SF () (Vertical v (Event (Span a)))) where
  toVoices = toVoices . toV

instance ToPitches a => Playable (Horizontal a) where
  toVoices h = toVoices (horizontal h :: SF () (Event (Span a)))

instance Playable a => Playable (Vertical v a) where
  toVoices = concatMap toVoices
  toExpressions = concatMap toExpressions

instance Playable a => Playable [a] where
  toVoices = concatMap toVoices
  toExpressions = concatMap toExpressions

-- | Every voice inside follows the envelope.
instance Playable a => Playable (Swelled a) where
  toVoices (Swelled _ a) = toVoices a
  toExpressions (Swelled e a) = fmap (const (Just e)) (toVoices a)

-- | A named piece, ready for the command line.
data Piece = forall a. Playable a => Piece
  { pieceName :: String
  , pieceDescription :: String
  , pieceTempo :: Double
  -- ^ Quarter notes per minute.
  , piecePrograms :: [Int]
  -- ^ General MIDI program per voice (0 = piano); missing voices use the
  -- last one given.
  , pieceVelocity :: Int
  -- ^ How hard every note is played, 1–127.
  , pieceReverb :: Int
  -- ^ Reverb send (MIDI controller 91), 0–127.
  , pieceMusic :: a
  }

------------------------------------------------------------------------------
-- Configuration

-- | What makes the sound.
data SynthChoice
  = SuperCollider
  | Midi -- ^ Whatever listens at 'cfgPort'
  deriving (Eq, Show)

data PlayConfig = PlayConfig
  { cfgSynth :: SynthChoice
  , cfgSoundfont :: Maybe FilePath
  -- ^ Where SuperCollider takes its instruments from. 'Nothing' looks for
  -- one in the usual place.
  , cfgBlock :: Int
  -- ^ How many samples SuperCollider works out at a time. More are safer, and fewer
  -- are quicker to answer a key.
  , cfgTempo :: Double
  -- ^ Quarter notes per minute.
  , cfgPort :: Maybe String
  -- ^ Where to send MIDI, for 'Midi': @"client:port"@ or part of a port's name
  -- (case-insensitive). 'Nothing' picks a synth automatically.
  , cfgVelocity :: Int
  , cfgReverb :: Int
  -- ^ How much goes to the reverb (MIDI controller 91), 0–127.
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
    { cfgSynth = SuperCollider
    , cfgSoundfont = Nothing
    , cfgBlock = 2048
    , cfgTempo = 120
    , cfgPort = Nothing
    , cfgVelocity = 90
    , cfgReverb = 40
    , cfgPrograms = []
    , cfgUntil = Nothing
    }

-- | How a piece asks to be played.
configFor :: Piece -> PlayConfig
configFor p =
  defaultConfig
    { cfgTempo = pieceTempo p
    , cfgPrograms = piecePrograms p
    , cfgVelocity = pieceVelocity p
    , cfgReverb = pieceReverb p
    }

------------------------------------------------------------------------------
-- Playing

play :: Playable a => a -> IO ()
play = playWith defaultConfig

-- | Something for a voice to do at a moment.
data Action
  = Start Sounding
  | Level Double -- ^ Loudness from now on, from 0 to 1

-- | How often loudness curves are sampled, in whole notes.
expressionStep :: Time
expressionStep = 1 / 64

-- | Every note and change of loudness with the number of its voice, from 0,
-- merged in time order. Loudness comes first at equal times, so a note
-- starts as loud as it should be.
schedule :: Playable a => PlayConfig -> a -> [(Time, Int, Action)]
schedule cfg music =
  limit . mergeAll $
    [ merge (levels i e) [(soundOnset s, i, Start s) | s <- v]
    | (i, v, e) <- zip3 [0 ..] (toVoices music) (toExpressions music <> repeat Nothing)
    ]
  where
    limit = maybe id (\t -> takeWhile (\(t', _, _) -> t' < t)) (cfgUntil cfg)
    mergeAll = foldr merge []
    merge xs [] = xs
    merge [] ys = ys
    merge xa@(x@(tx, _, _) : xs) ya@(y@(ty, _, _) : ys)
      | tx <= ty = x : merge xs ya
      | otherwise = y : merge xa ys

    -- Samples of the curve, left out where MIDI could not tell them apart.
    levels _ Nothing = []
    levels i (Just e) =
      dedupe (-1)
        [(t, i, sampleEnvelope e t) | t <- takeWhile (<= envelopeEnd e) (iterate (+ expressionStep) 0)]
    dedupe :: Int -> [(Time, Int, Double)] -> [(Time, Int, Action)]
    dedupe _ [] = []
    dedupe before ((t, i, x) : more)
      | step == before = dedupe before more
      | otherwise = (t, i, Level x) : dedupe step more
      where step = round (127 * x)

-- | Play in real time. Ctrl-C stops cleanly.
playWith :: Playable a => PlayConfig -> a -> IO ()
playWith cfg music = withSynth cfg $ \synth -> playOn synth cfg music

-- | The synth a configuration asks for.
withSynth :: PlayConfig -> (Synth -> IO a) -> IO a
withSynth cfg = case cfgSynth cfg of
  SuperCollider -> withSuperCollider (cfgBlock cfg) (cfgSoundfont cfg)
  Midi -> withMidi (cfgPort cfg)

-- | Play on a synth that is there already.
playOn :: Playable a => Synth -> PlayConfig -> a -> IO ()
playOn synth cfg music = do
  part <- synthPiece synth (setupFor cfg music)
  printf "Playing on %s at %.0f bpm. Ctrl-C to stop.\n" (synthName synth) (cfgTempo cfg)
  begun <- getMonotonicTime
  let waitFor t = do
        dt <- subtract (t - synthAhead synth) <$> getMonotonicTime
        when (dt < 0) $ threadDelay (ceiling (negate dt * 1e6))
  flip onException (partStop part) $ do
    -- The first note needs its warning too.
    end <- perform waitFor (begun + 2 * synthAhead synth) cfg music part
    waitFor (end + synthAhead synth)
    partFinish part end

setupFor :: Playable a => PlayConfig -> a -> Setup
setupFor cfg music =
  Setup
    { setupPrograms = programsFor cfg (length (toVoices music))
    , setupVelocity = cfgVelocity cfg
    , setupReverb = cfgReverb cfg
    }

-- | Send all of it, in order, waiting before each thing as told to. Gives back
-- when the last of it ends.
perform :: Playable a => (Seconds -> IO ()) -> Seconds -> PlayConfig -> a -> Part -> IO Seconds
perform waitFor start cfg music part = loop 0 start Set.empty (schedule cfg music)
  where
    clock t = start + fromRational t * 240 / cfgTempo cfg

    -- Pending note-offs, keyed by (time, sequence number) so equal times
    -- stay distinct.
    loop :: Int -> Seconds -> Set.Set (Time, Int, Int, Int) -> [(Time, Int, Action)] -> IO Seconds
    loop n end offs ons = case Set.minView offs of
      -- Note-offs go first when due, so a repeated pitch is re-struck.
      Just ((toff, _, v, p), offs')
        | all (\(ton, _, _) -> toff <= ton) (take 1 ons) -> do
            waitFor (clock toff)
            partOff part (clock toff) v (fromIntegral p)
            loop n (max end (clock toff)) offs' ons
      _ -> case ons of
        [] -> pure end
        (tc, v, Level x) : later -> do
          waitFor (clock tc)
          partLevel part (clock tc) v x
          loop n end offs later
        (ton, v, Start s) : later -> do
          waitFor (clock ton)
          let ps = filter (\p -> p >= 0 && p <= 127) (soundPitches s)
          forM_ ps $ partOn part (clock ton) v . fromIntegral
          let offs' =
                foldr Set.insert offs
                  [(ton + soundDuration s, n + i, v, p) | (i, p) <- zip [0 ..] ps]
          loop (n + length ps) end offs' later

-- | The General MIDI program for each of @n@ voices; voices beyond the
-- configured list reuse its last entry (or piano).
programsFor :: PlayConfig -> Int -> [Int]
programsFor cfg n = take n (ps <> repeat (foldl (\_ p -> p) 0 ps))
  where
    ps = cfgPrograms cfg

-- | Print the notes instead of playing them (no synth needed). Stops after
-- 'cfgUntil', or after 400 notes for pieces that never end.
printNotes :: Playable a => PlayConfig -> a -> IO ()
printNotes cfg music = do
  let ns = [(t, v, s) | (t, v, Start s) <- schedule cfg music, not (null (soundPitches s))]
      shown = maybe (take 400) (const id) (cfgUntil cfg) ns
  forM_ shown $ \(t, v, s) ->
    printf "%9s  voice %-2d  %-8s  %s\n"
      (showTime t) v (showTime (soundDuration s))
      (unwords (fmap (noteName . fromMidi) (soundPitches s)))
  unless (null (drop (length shown) ns)) $
    putStrLn "... (truncated; use --until)"
  where
    showTime :: Time -> String
    showTime r
      | denominator r == 1 = show (numerator r)
      | otherwise = show (numerator r) <> "/" <> show (denominator r)
