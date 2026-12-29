{-# LANGUAGE DeriveAnyClass    #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Playing from a Stream Deck, as a plugin of PowerDeck.
--
-- PowerDeck is the router and this a dealer, both from Postillon. It says
-- when each key goes down and comes up again, and on which page. One page of
-- the deck belongs to the music: its first keys start and stop the pieces,
-- and the others are notes that sound for as long as they are held.
module Music.Deck
  ( DeckConfig (..)
  , defaultDeck
  , runDeck

    -- * What the keys do
  , Meaning (..)
  , meaning

    -- * What is said
  , Happened (..)
  , Wish (..)
  , pack
  , unpack
  ) where

import Codec.Serialise (Serialise, deserialiseOrFail, serialise)
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import System.IO

import Data.Flow.Zio.Common
import Data.Flow.Zio.Socket

import Music.MIDI.ALSA
import Music.Pitch
import Music.Play

------------------------------------------------------------------------------
-- What the keys do

data Meaning
  = PlayPiece Int -- ^ Which piece, from 0
  | HoldNote Int  -- ^ A MIDI note number
  | Nothing'      -- ^ Too high to be a note
  deriving (Eq, Show)

-- | What a key does when there are so many pieces: the pieces first, then the
-- white keys of a piano, up from middle C.
meaning :: Int -> Int -> Meaning
meaning count key
  | key < count = PlayPiece key
  | p : _ <- toPitches (fromIntegral (key - count) :: Note 7), p <= 127 = HoldNote p
  | otherwise = Nothing'

------------------------------------------------------------------------------
-- What is said: the same as PowerDeck.Plugins.Message, in CBOR

-- | From PowerDeck. The deck's serial number, the page by number and name, and
-- the key, counted from 0.
data Happened
  = Pressed Text Int Text Int
  | Released Text Int Text Int
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Serialise)

-- | To PowerDeck.
data Wish
  = ShowPage Text Int
  | ShowState Text Int Int Int -- ^ Deck, page, key and state
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Serialise)

pack :: Serialise a => a -> ByteString
pack = BL.toStrict . serialise

unpack :: Serialise a => ByteString -> Either String a
unpack = first show . deserialiseOrFail . BL.fromStrict

------------------------------------------------------------------------------
-- Running

data DeckConfig = DeckConfig
  { deckPage :: String
  -- ^ The name of the page that is ours, in any case.
  , deckPort :: Maybe String
  -- ^ As 'cfgPort'.
  , deckProgram :: Int
  -- ^ General MIDI program for the notes.
  , deckVelocity :: Int
  }
  deriving (Show)

defaultDeck :: DeckConfig
defaultDeck = DeckConfig {deckPage = "Music", deckPort = Nothing, deckProgram = 0, deckVelocity = 100}

-- | The channel for held notes. Pieces take channels from the bottom, so most
-- leave this one free. One with 15 voices does not: see 'playingProgram'.
noteChannel :: Int
noteChannel = 15

-- | A piece under way, and the key that started it.
data Playing = Playing
  { playingPiece :: Int
  , playingLight :: Int -> Wish -- ^ Shows a state on its key
  , playingStop :: IO ()        -- ^ Returns once it is silent
  , playingOver :: MVar ()
  , playingProgram :: Maybe Int -- ^ Its instrument on 'noteChannel', if it uses that
  }

-- | Follows the deck until stopped. Then everything falls silent.
runDeck :: DeckConfig -> [Piece] -> IO ()
runDeck cfg pieces = do
  endpoint <- whereToMeet
  me <- either (ioError . userError) pure (uniqueIDFromString "haskell-music")
  -- So that a busy piece does not hold up the keys.
  setNumCapabilities . max 2 =<< getNumCapabilities
  withOutput "haskell-music-deck" $ \out -> do
    port <- either (ioError . userError) pure . choosePort (deckPort cfg) =<< listPorts out
    connectTo out port
    synth <- newIORef port
    putStrLn (describeKeys cfg pieces)
    putStrLn ("Waiting for PowerDeck at " <> endpoint <> ". Ctrl-C to stop.")
    withDealer endpoint me (follow cfg pieces out synth)

follow :: DeckConfig -> [Piece] -> Output -> IORef MidiPort -> Socket 'Dealer -> IO ()
follow cfg pieces out synth powerdeck = do
  held <- newIORef Set.empty
  playing <- newIORef Nothing
  count <- newIORef 0
  met <- newIORef False
  -- When we last said Hello, and whether PowerDeck has answered since.
  greeting <- newIORef (0, True)
  let ask wish = do
        n <- readIORef count
        writeIORef count (n + 1)
        send powerdeck (Data (BSPayload n (pack wish)))

      -- PowerDeck forgets us when it restarts, so say Hello now and then.
      -- But not over and over while it is away: those would only pile up.
      greet = do
        now <- getMonotonicTime
        (at, answered) <- readIORef greeting
        when (now - at > (if answered then 3 else 30)) $ do
          writeIORef greeting (now, False)
          send powerdeck Hello

      hear = receive powerdeck >>= \case
        Right Ack -> do
          modifyIORef' greeting (\(at, _) -> (at, True))
          known <- readIORef met
          unless known $ writeIORef met True >> putStrLn "PowerDeck is there."
        Right (Data p) -> either complain happened (unpack (bs p))
        Right other -> complain ("did not expect " <> show other)
        Left why -> complain why
      complain why = hPutStrLn stderr ("From PowerDeck: " <> why)

      happened = \case
        Pressed deck page name key | ours name -> case meaning (length pieces) key of
          PlayPiece n -> toggle n (ShowState deck page key)
          HoldNote p -> noteOn p
          Nothing' -> pure ()
        Released _ _ name key | ours name, HoldNote p <- meaning (length pieces) key -> noteOff p
        _ -> pure ()
      ours name = T.toCaseFold (T.strip name) == T.toCaseFold (T.pack (deckPage cfg))

      -- An instrument counts for the notes that start after it is chosen. So
      -- one channel can serve both us and a piece, if we put its own back.
      noteOn p = do
        reconnect (deckPort cfg) out synth
        putStrLn ("  " <> noteName (fromMidi p))
        theirs <- (>>= playingProgram) <$> readIORef playing
        let choose n = sendShort out (0xC0 + noteChannel) n 0
        choose (deckProgram cfg)
        sendShort out (0x90 + noteChannel) p (deckVelocity cfg)
        mapM_ choose theirs
        modifyIORef' held (Set.insert p)
      noteOff p = do
        sendShort out (0x80 + noteChannel) p 0
        modifyIORef' held (Set.delete p)

      toggle n light = do
        before <- readIORef playing
        stop
        unless (fmap playingPiece before == Just n) $
          forM_ (take 1 (drop n pieces)) $ \piece -> do
            putStrLn ("> " <> pieceName piece)
            new <- start (deckPort cfg) n light piece
            writeIORef playing (Just new)
            ask (light 2)

      stop = readIORef playing >>= mapM_ (\p -> do
        writeIORef playing Nothing
        playingStop p
        ask (playingLight p 1))

      -- One that came to its end by itself.
      notice = readIORef playing >>= mapM_ (\p -> do
        over <- not <$> isEmptyMVar (playingOver p)
        when over stop)

      quiet = do
        stop
        readIORef held >>= mapM_ noteOff
  forever (do
    greet
    notice
    -- Comes back at once when there is something to hear.
    ready <- waitReadable powerdeck 100
    when ready hear) `finally` quiet

-- | A synth that restarts forgets who was connected to it, and may come back
-- under another number. Pieces connect afresh each time, but the notes share
-- one connection, so this renews it. Does no harm when it still stands.
reconnect :: Maybe String -> Output -> IORef MidiPort -> IO ()
reconnect want out synth = do
  ports <- listPorts out
  before <- readIORef synth
  let still = filter (== before) ports
  case still of
    port : _ -> void (try @IOException (connectTo out port)) -- refused if it still stands
    [] -> case choosePort want ports of
      Left why -> hPutStrLn stderr why
      Right port -> try (connectTo out port) >>= \case
        Left e -> hPutStrLn stderr (displayException (e :: IOException))
        Right () -> writeIORef synth port

-- | Plays a piece alongside.
start :: Maybe String -> Int -> (Int -> Wish) -> Piece -> IO Playing
start port n light piece@Piece {pieceMusic = music} = do
  over <- newEmptyMVar
  thread <- forkFinally (playWith (configFor piece) {cfgPort = port} music) $ \end -> do
    case end of
      Left e | Just ThreadKilled <- fromException e -> pure ()
             | otherwise -> hPutStrLn stderr (pieceName piece <> ": " <> displayException e)
      Right () -> pure ()
    putMVar over ()
  pure Playing
    { playingPiece = n
    , playingLight = light
    , playingStop = killThread thread >> readMVar over
    , playingOver = over
    , playingProgram = lookup noteChannel (reverse (zip channels programs))
    }
  where
    programs = programsFor (configFor piece) (length (toVoices music))

-- | Where PowerDeck listens. It looks at the same variable.
whereToMeet :: IO Endpoint
whereToMeet = lookupEnv "POWERDECK_PLUGINS" >>= \case
  Just "off" -> ioError (userError "POWERDECK_PLUGINS is off, so PowerDeck takes no plugins.")
  Just e | e /= "" -> pure e
  _ -> lookupEnv "XDG_RUNTIME_DIR" >>= \case
    Just dir -> pure ("ipc://" <> dir <> "/powerdeck.sock")
    Nothing -> ioError (userError "Set POWERDECK_PLUGINS to where PowerDeck listens.")

-- | Keys are counted from 1 here, as in PowerDeck's window.
describeKeys :: DeckConfig -> [Piece] -> String
describeKeys cfg pieces = unlines $
  ("On the page called " <> show (deckPage cfg) <> ":")
    : ["  Key " <> show k <> "  " <> pieceName p | (k, p) <- zip [1 :: Int ..] pieces]
    <> ["  Key " <> show (length pieces + 1) <> " and up  notes from " <> noteName (fromMidi 60) <> ", for as long as you hold them"]
