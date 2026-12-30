{-# LANGUAGE OverloadedStrings #-}

-- | Playing from a Stream Deck, as a client of PowerDeck.
--
-- It sends PowerDeck two pages of its own: one with a key for each piece, and one
-- that is a keyboard, whose notes sound for as long as they are held. PowerDeck says
-- when a key goes down and comes up again, in the words we gave it. All of that is
-- in "Music.Deck.Client"; this says what is on the pages, and plays.
module Music.Deck
  ( DeckConfig (..)
  , defaultDeck
  , runDeck

    -- * What the keys do
  , Meaning (..)
  , command
  , meaning
  , notesFor
  , Keyboard (..)
  , keyboardFor

    -- * What is on the pages
  , design
  , pieceKeys
  ) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import System.IO
import Text.Read (readMaybe)

import Music.Deck.Client
import Music.MIDI.ALSA
import Music.Pitch
import Music.Play

------------------------------------------------------------------------------
-- What the keys do

data Meaning
  = PlayPiece String -- ^ By name. The same again stops it.
  | HoldNote Int     -- ^ A MIDI note number
  | Shift Int        -- ^ The keyboard, by so many octaves
  deriving (Eq, Show)

-- | How a key says it to us.
command :: Meaning -> Text
command = \case
  PlayPiece name -> "piece " <> T.pack name
  HoldNote p -> "note " <> number p
  Shift n -> "octave " <> number n

meaning :: Text -> Maybe Meaning
meaning said = case T.breakOn " " said of
  ("piece", name) -> Just (PlayPiece (T.unpack (T.drop 1 name)))
  ("note", p) -> HoldNote <$> readMaybe (T.unpack p)
  ("octave", n) -> Shift <$> readMaybe (T.unpack n)
  _ -> Nothing

number :: Int -> Text
number = T.pack . show

------------------------------------------------------------------------------
-- What is on the pages

-- | The notes of a keyboard with so many keys, up from the C of an octave: every
-- semitone if there is room for an octave of them, or else only the white ones.
notesFor :: Int -> Int -> [Int]
notesFor octave room = takeWhile (<= 127) . take room $
  if room >= 12 then [from ..] else filter (not . black) [from ..]
  where from = 12 * (octave + 1)

black :: Int -> Bool
black p = p `mod` 12 `elem` [1, 3, 6, 8, 10]

-- | Where things are on a deck: each note by its key, and the keys that move the
-- keyboard down and up and lead to the scores.
data Keyboard = Keyboard
  { keyNotes :: [(Int, Int)] -- ^ Key, from 0 at the top left, and MIDI note
  , keyDown, keyUp, keyScores :: Int
  }
  deriving (Eq, Show)

-- | A keyboard that fits a deck with so many columns and rows. Eight columns are enough
-- for a piano: a row of white keys from C to C with the black ones above, where they
-- belong, and the lowest octave nearest to the player. The keys that are not notes go
-- where a piano has no black key either. Smaller decks have the notes one after
-- the other.
keyboardFor :: Int -> Int -> Int -> Keyboard
keyboardFor octave cols rows
  | cols >= 8 && manuals > 0 =
      Keyboard [n | o <- [0 .. manuals - 1], n@(_, p) <- manual o, p <= 127] 0 3 7
  | otherwise = Keyboard (zip [0 ..] (notesFor octave (size - 3))) (size - 3) (size - 2) (size - 1)
  where
    size = cols * rows
    manuals = rows `div` 2
    manual o =
      [ (row * cols + col, 12 * (octave + 1 + o) + step)
      | (row, steps) <- [(top o, [(1, 1), (2, 3), (4, 6), (5, 8), (6, 10)]), (top o + 1, zip [0 ..] [0, 2, 4, 5, 7, 9, 11, 12])]
      , (col, step) <- steps ]
    top o = 2 * (manuals - 1 - o)

-- | The pages, for decks of any size. Those with more pieces than keys get more pages.
design :: Int -> [Piece] -> [DeckShape] -> Design
design octave pieces decks = Design (concatMap pages decks) pictures
  where
    pages d = zipWith (scores d) [0 ..] (paged d pieces) <> [keyboard d]
    size d = deckColumns d * deckRows d

    scores d i some = Sheet (deckSerial d) (scoresPage i) (if i == 0 then "Scores" else "Scores " <> number (i + 1)) $
      [ Pad k (command (PlayPiece (pieceName p))) Stay 1
          [ (named d p) {padPicture = "play", padPaper = "#1f2430"}, (named d p) {padPicture = "stop", padPaper = "#14532d"} ]
      | (k, p) <- zip [0 ..] some ]
      <> [ Pad (size d - 2) "" (ToSheet (if i + 1 < length (paged d pieces) then scoresPage (i + 1) else "keys")) 1
             [small d (if i + 1 < length (paged d pieces) then "More" else "Keys") "keys"]
         , Pad (size d - 1) "" Home 1 [small d "Home" "home"] ]

    keyboard d = Sheet (deckSerial d) "keys" "Keys" $
      [Pad k (command (HoldNote p)) Stay 1 [note d p] | (k, p) <- keyNotes board]
      <> [ Pad (keyDown board) (command (Shift (-1))) Stay 1 [(sized d 14 "Octave\n\8722") {padPaper = "#312e81"}]
         , Pad (keyUp board) (command (Shift 1)) Stay 1 [(sized d 14 "Octave\n+") {padPaper = "#312e81"}]
         , Pad (keyScores board) "" (ToSheet (scoresPage 0)) 1 [small d "Scores" "play"] ]
      where board = keyboardFor octave (deckColumns d) (deckRows d)

    note d p
      | black p = (sized d 14 (label p)) {padPaper = "#101014"}
      | otherwise = (sized d 14 (label p)) {padPaper = "#f4f1ea", padInk = "#101014"}
    -- Small enough for the longest name.
    named d p = sized d 10 (T.pack (pieceName p))
    small d t picture = (sized d 12 t) {padPicture = picture, padPaper = "#312e81"}
    label = T.pack . noteName . fromMidi
    -- Text in proportion to the key. The sizes are for keys of 72 pixels.
    sized d n t = (padFace t) {padSize = if deckPixels d > 0 then round (n * fromIntegral (deckPixels d) / 72 :: Double) else round n}

-- | The pieces on each of the pages for them, leaving room for the two keys that lead
-- elsewhere.
paged :: DeckShape -> [Piece] -> [[Piece]]
paged d = go
  where
    room = max 1 (deckColumns d * deckRows d - 2)
    go ps = case splitAt room ps of
      (some, []) -> [some]
      (some, more) -> some : go more

scoresPage :: Int -> Text
scoresPage i = if i == 0 then "scores" else "scores " <> number (i + 1)

-- | Where a piece has its keys: deck, page and key.
pieceKeys :: [Piece] -> [DeckShape] -> String -> [(Text, Text, Int)]
pieceKeys pieces decks name =
  [ (deckSerial d, scoresPage i, k)
  | d <- decks, (i, some) <- zip [0 ..] (paged d pieces), (k, p) <- zip [0 ..] some, pieceName p == name ]

pictures :: [Picture]
pictures = [Picture name (drawing shapes) | (name, shapes) <-
  [ ("play", "<path d='M38 18v44l34-22z' fill='#e5e7eb'/>")
  , ("stop", "<rect x='32' y='22' width='36' height='36' rx='4' fill='#86efac'/>")
  , ("keys", "<path d='M22 16h56v44H22z' fill='#f4f1ea'/><path d='M40 16v44M60 16v44' stroke='#101014' stroke-width='2'/><path d='M34 16h12v26H34zM54 16h12v26H54z' fill='#101014'/>")
  , ("home", "<path d='M50 14 22 38h8v22h40V38h8z' fill='#e5e7eb'/>") ]]
  where
    drawing :: Text -> BS.ByteString
    drawing shapes = encodeUtf8 ("<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 100 100'>" <> shapes <> "</svg>")

------------------------------------------------------------------------------
-- Running

data DeckConfig = DeckConfig
  { deckPort :: Maybe String
  -- ^ As 'cfgPort'.
  , deckProgram :: Int
  -- ^ General MIDI program for the notes.
  , deckVelocity :: Int
  }
  deriving (Show)

defaultDeck :: DeckConfig
defaultDeck = DeckConfig {deckPort = Nothing, deckProgram = 0, deckVelocity = 100}

-- | The channel for held notes. Pieces take channels from the bottom, so most
-- leave this one free. One with 15 voices does not: see 'playingProgram'.
noteChannel :: Int
noteChannel = 15

-- | A piece under way.
data Playing = Playing
  { playingPiece :: String
  , playingStop :: IO ()        -- ^ Returns once it is silent
  , playingOver :: MVar ()
  , playingProgram :: Maybe Int -- ^ Its instrument on 'noteChannel', if it uses that
  }

-- | Follows the deck until stopped. Then everything falls silent.
runDeck :: DeckConfig -> [Piece] -> IO ()
runDeck cfg pieces = do
  -- So that a busy piece does not hold up the keys.
  setNumCapabilities . max 2 =<< getNumCapabilities
  withOutput "haskell-music-deck" $ \out -> do
    port <- either (ioError . userError) pure . choosePort (deckPort cfg) =<< listPorts out
    connectTo out port
    synth <- newIORef port
    putStrLn "Waiting for PowerDeck. Ctrl-C to stop."
    follow cfg pieces out synth

follow :: DeckConfig -> [Piece] -> Output -> IORef MidiPort -> IO ()
follow cfg pieces out synth = do
  held <- newIORef Set.empty
  playing <- newIORef Nothing
  octave <- newIORef 4
  decks <- newIORef []
  shown <- newIORef Set.empty -- the decks our pages have come forward on
  events <- newChan
  let pages ds = writeIORef decks ds >> (\o -> design o pieces ds) <$> readIORef octave

      -- What is heard runs on a thread of its own, one thing after another.
      dealWith powerdeck = \case
        KeyDown said _ -> case meaning said of
          Just (HoldNote p) -> noteOn p
          Just (PlayPiece name) -> toggle powerdeck name
          Just (Shift n) -> do
            before <- readIORef octave
            writeIORef octave (max (-1) (min 8 (before + n)))
            redesign powerdeck
          Nothing -> pure ()
        KeyUp said _ | Just (HoldNote p) <- meaning said -> noteOff p
        KeyUp _ _ -> pure ()
        Ready -> do
          -- Once on each deck. After that, which page it shows is up to the player.
          there <- Set.fromList . fmap deckSerial <$> readIORef decks
          already <- readIORef shown
          forM_ (there Set.\\ already) $ \d -> do
            putStrLn ("Your pages are on the deck" <> (if T.null d then "." else " " <> T.unpack d <> "."))
            showSheet powerdeck d (scoresPage 0)
          writeIORef shown (Set.union there already)
          -- It has kept them as they were, which may be as we left them last time.
          now <- fmap playingPiece <$> readIORef playing
          forM_ pieces $ \p -> light powerdeck (pieceName p) (now == Just (pieceName p))
        Gone -> do
          putStrLn "PowerDeck has gone. Waiting for it to come back."
          readIORef held >>= mapM_ noteOff
        Trouble why -> hPutStrLn stderr ("PowerDeck: " <> T.unpack why)

      light powerdeck name on = do
        ds <- readIORef decks
        forM_ (pieceKeys pieces ds name) $ \(deck, sheet, k) -> showFace powerdeck deck sheet k (if on then 2 else 1)

      -- An instrument counts for the notes that start after it is chosen. So
      -- one channel can serve both us and a piece, if we put its own back.
      sound p = do
        theirs <- (>>= playingProgram) <$> readIORef playing
        let choose n = sendShort out (0xC0 + noteChannel) n 0
        choose (deckProgram cfg)
        sendShort out (0x90 + noteChannel) p (deckVelocity cfg)
        mapM_ choose theirs
      noteOn p = do
        -- First the note, and only then whether anyone was listening.
        sound p
        modifyIORef' held (Set.insert p)
        again <- reconnect (deckPort cfg) out synth
        when again (sound p)
        putStrLn ("  " <> noteName (fromMidi p))
      noteOff p = do
        sendShort out (0x80 + noteChannel) p 0
        modifyIORef' held (Set.delete p)

      toggle powerdeck name = do
        before <- readIORef playing
        stop powerdeck
        unless (fmap playingPiece before == Just name) $
          forM_ (take 1 (filter ((== name) . pieceName) pieces)) $ \piece -> do
            putStrLn ("> " <> name)
            new <- start (deckPort cfg) piece (writeChan events Nothing)
            writeIORef playing (Just new)
            light powerdeck name True

      stop powerdeck = readIORef playing >>= mapM_ (\p -> do
        writeIORef playing Nothing
        playingStop p
        light powerdeck (playingPiece p) False)

      -- One that came to its end by itself.
      notice powerdeck = readIORef playing >>= mapM_ (\p -> do
        over <- not <$> isEmptyMVar (playingOver p)
        when over (stop powerdeck))

      quiet = do
        readIORef playing >>= mapM_ playingStop
        readIORef held >>= mapM_ noteOff
  withClient "haskell-music" pages (writeChan events . Just) (\powerdeck ->
    forever (readChan events >>= maybe (notice powerdeck) (dealWith powerdeck))) `finally` quiet

-- | A synth that restarts forgets who was connected to it, and may come back
-- under another number. Pieces connect afresh each time, but the notes share
-- one connection, so this renews it. Says whether it had to: it does nothing when
-- that still stands.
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

-- | Plays a piece alongside, and says when it is over.
start :: Maybe String -> Piece -> IO () -> IO Playing
start port piece@Piece {pieceMusic = music} done = do
  over <- newEmptyMVar
  thread <- forkFinally (playWith (configFor piece) {cfgPort = port} music) $ \end -> do
    case end of
      Left e | Just ThreadKilled <- fromException e -> pure ()
             | otherwise -> hPutStrLn stderr (pieceName piece <> ": " <> displayException e)
      Right () -> pure ()
    putMVar over ()
    done
  pure Playing
    { playingPiece = pieceName piece
    , playingStop = killThread thread >> readMVar over
    , playingOver = over
    , playingProgram = lookup noteChannel (reverse (zip channels programs))
    }
  where
    programs = programsFor (configFor piece) (length (toVoices music))
