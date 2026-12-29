module Main (main) where

import qualified Ex.Chorale
import qualified Ex.DyadExpansion
import qualified Ex.StarGate
import qualified Ex.Tintinnabuli
import qualified Ex.Zarathustra
import Control.Concurrent (myThreadId, throwTo)
import Control.Exception (AsyncException (UserInterrupt))
import Music
import Music.Deck
import Music.Render
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import System.Posix.Signals (Handler (Catch), installHandler, sigTERM)
import Text.Read (readMaybe)

pieces :: [Piece]
pieces =
  [ Ex.DyadExpansion.piece
  , Ex.Tintinnabuli.piece
  , Ex.Chorale.piece
  , Ex.Zarathustra.piece
  , Ex.StarGate.piece
  ]

usage :: String
usage =
  unlines
    [ "Usage:"
    , "  Music list                        list the pieces"
    , "  Music ports                       list MIDI ports you can play to"
    , "  Music play  PIECE [OPTIONS]       play in real time over ALSA MIDI"
    , "  Music print PIECE [OPTIONS]       print the notes instead"
    , "  Music render PIECE [OPTIONS]      write PIECE.mid and a normalised PIECE.wav"
    , "  Music deck [DECK OPTIONS]         play from a Stream Deck, through PowerDeck"
    , ""
    , "Options:"
    , "  --bpm N        tempo in quarter notes per minute"
    , "  --port P       \"client:port\" or part of a port name (e.g. fluid)"
    , "  --until T      stop at T whole notes (e.g. 8 or 33/4)"
    , "  --velocity V   MIDI velocity, 1-127"
    , "  --reverb R     reverb amount, 0-127"
    , ""
    , "Render options:"
    , "  --out FILE         WAV file to write (default PIECE.wav)"
    , "  --soundfont FILE   .sf2 to render with (default SGM, else FluidR3)"
    , "  --midi-only        only write the .mid file"
    , ""
    , "Deck options:"
    , "  --page NAME    the page of the deck to use (default Music)"
    , "  --program N    General MIDI instrument for the notes, 0-127 (default 0, piano)"
    , "  --port P       as above"
    ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["list"] -> mapM_ describe pieces
    ["ports"] -> showPorts
    "deck" : opts -> either (\err -> die' (err <> "\n" <> usage)) deck (deckOpts opts defaultDeck)
    "play" : name : opts -> withPiece name opts playWith
    "print" : name : opts -> withPiece name opts printNotes
    "render" : name : opts -> do
      let (out, opts1) = takeOpt "--out" opts
          (sf, opts2) = takeOpt "--soundfont" opts1
          midiOnly = "--midi-only" `elem` opts2
          rest' = filter (/= "--midi-only") opts2
      withPiece name rest' $ \cfg music -> do
        let midiPath = name <> ".mid"
            wavPath = maybe (name <> ".wav") id out
            rc = maybe defaultRender (\f -> defaultRender {renderSoundfonts = [f]}) sf
        if midiOnly
          then writeMidiFile cfg midiPath music >> putStrLn ("Wrote " <> midiPath)
          else renderPiece rc cfg midiPath wavPath music
    _ -> putStr usage
  where
    describe p = putStrLn (pad 14 (pieceName p) <> pieceDescription p)
    pad n s = s <> replicate (n - length s) ' '

withPiece :: String -> [String] -> (forall a. Playable a => PlayConfig -> a -> IO ()) -> IO ()
withPiece name opts run =
  case filter ((== name) . pieceName) pieces of
    piece@Piece {pieceMusic = music} : _ ->
      case parseOpts opts (configFor piece) of
        Right cfg -> run cfg music
        Left err -> die' (err <> "\n" <> usage)
    [] -> die' ("Unknown piece " <> show name <> ". Try: Music list")

-- | Stopped by systemd or @kill@, it should fall silent just as after Ctrl-C.
deck :: DeckConfig -> IO ()
deck cfg = do
  hSetBuffering stdout LineBuffering
  me <- myThreadId
  _ <- installHandler sigTERM (Catch (throwTo me UserInterrupt)) Nothing
  runDeck cfg pieces

deckOpts :: [String] -> DeckConfig -> Either String DeckConfig
deckOpts [] cfg = Right cfg
deckOpts ("--page" : v : more) cfg = deckOpts more cfg {deckPage = v}
deckOpts ("--port" : v : more) cfg = deckOpts more cfg {deckPort = Just v}
deckOpts ("--program" : v : more) cfg = do
  n <- readArg "--program" v
  deckOpts more cfg {deckProgram = max 0 (min 127 n)}
deckOpts (o : _) _ = Left ("Unknown option " <> o)

parseOpts :: [String] -> PlayConfig -> Either String PlayConfig
parseOpts [] cfg = Right cfg
parseOpts ("--bpm" : v : more) cfg = do
  bpm <- readArg "--bpm" v
  parseOpts more cfg {cfgTempo = bpm}
parseOpts ("--port" : v : more) cfg = parseOpts more cfg {cfgPort = Just v}
parseOpts ("--until" : v : more) cfg = do
  t <- readTime v
  parseOpts more cfg {cfgUntil = Just t}
parseOpts ("--velocity" : v : more) cfg = do
  vel <- readArg "--velocity" v
  parseOpts more cfg {cfgVelocity = max 1 (min 127 vel)}
parseOpts ("--reverb" : v : more) cfg = do
  r <- readArg "--reverb" v
  parseOpts more cfg {cfgReverb = max 0 (min 127 r)}
parseOpts (o : _) _ = Left ("Unknown option " <> o)

-- | Pull @--flag VALUE@ out of an argument list.
takeOpt :: String -> [String] -> (Maybe String, [String])
takeOpt flag = go
  where
    go (f : v : more) | f == flag = (Just v, more)
    go (x : more) = fmap (x :) (go more)
    go [] = (Nothing, [])

readArg :: Read a => String -> String -> Either String a
readArg flag v = maybe (Left ("Bad value for " <> flag <> ": " <> v)) Right (readMaybe v)

-- | Accepts @8@, @2.5@ or @33/4@.
readTime :: String -> Either String Time
readTime v = case break (== '/') v of
  (n, '/' : d) | Just n' <- readMaybe n, Just d' <- readMaybe d, d' /= 0 ->
    Right (fromInteger n' / fromInteger d')
  _ -> case readMaybe v :: Maybe Double of
    Just x -> Right (toRational x)
    Nothing -> Left ("Bad value for --until: " <> v)

die' :: String -> IO a
die' msg = hPutStrLn stderr msg >> exitFailure
