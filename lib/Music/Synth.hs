-- | What the player needs from whatever makes the sound.
--
-- "Music.Play" works out which notes happen when. A 'Synth' makes them
-- heard. There are two: "Music.SuperCollider", and "Music.MIDI.Synth" for
-- anything that listens to MIDI.
module Music.Synth
  ( Synth (..)
  , Part (..)
  , Setup (..)
  , Seconds

    -- * For those who write one
  , Held
  , newHeld
  , press
  , release
  , releaseAll
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map

-- | A moment on the clock of 'GHC.Clock.getMonotonicTime'.
type Seconds = Double

-- | How a group of voices should sound.
data Setup = Setup
  { setupPrograms :: [Int]
  -- ^ General MIDI program of each voice, which is also how many there are.
  , setupVelocity :: Int
  -- ^ How hard every note is played, 1–127.
  , setupReverb :: Int
  -- ^ How much goes to the reverb, 0–127.
  }
  deriving (Show)

data Synth = Synth
  { synthName :: String
  , synthAhead :: Seconds
  -- ^ How long before it is due a note should be sent. A synth that puts
  -- notes in their place by itself needs some warning; others want none.
  , synthPiece :: Setup -> IO Part
  -- ^ Get ready to play a piece.
  , synthKeys :: Setup -> IO Part
  -- ^ Get ready for notes held by hand, in one voice, over whatever piece
  -- is playing.
  , synthRefresh :: IO Bool
  -- ^ Find the synth again if it has restarted. Says whether it had.
  }

-- | Voices, numbered from 0. The times are when a thing should be heard.
data Part = Part
  { partOn :: Seconds -> Int -> Double -> IO ()
  -- ^ Voice and MIDI note number. That may lie between two keys, but plain
  -- MIDI plays the nearest one.
  , partOff :: Seconds -> Int -> Double -> IO ()
  , partLevel :: Seconds -> Int -> Double -> IO ()
  -- ^ Loudness of a voice, from 0 to 1, as in "Music.Dynamics".
  , partFinish :: Seconds -> IO ()
  -- ^ The piece is over. What still rings may ring out.
  , partStop :: IO ()
  -- ^ Silence, now.
  }

------------------------------------------------------------------------------

-- | The notes that are down, and how many times over.
newtype Held k a = Held (IORef (Map.Map k (Int, a)))

newHeld :: IO (Held k a)
newHeld = Held <$> newIORef Map.empty

-- | A note starts. If it was down already, this gives back what it was, which
-- has to end so that it can be struck again.
press :: Ord k => Held k a -> k -> a -> IO (Maybe a)
press (Held ref) k new = atomicModifyIORef' ref $ \m ->
  (Map.insertWith (\_ (n, _) -> (n + 1, new)) k (1, new) m, snd <$> Map.lookup k m)

-- | A note ends. Gives back what to end, unless something else still holds it.
release :: Ord k => Held k a -> k -> IO (Maybe a)
release (Held ref) k = atomicModifyIORef' ref $ \m -> case Map.lookup k m of
  Just (n, a) | n > 1 -> (Map.insert k (n - 1, a) m, Nothing)
              | otherwise -> (Map.delete k m, Just a)
  Nothing -> (m, Nothing)

releaseAll :: Held k a -> IO [(k, a)]
releaseAll (Held ref) = atomicModifyIORef' ref $ \m -> (Map.empty, [(k, a) | (k, (_, a)) <- Map.toList m])
