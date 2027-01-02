module Main (main) where

import qualified Ex.Chorale
import qualified Ex.DyadExpansion
import qualified Ex.Profundo
import qualified Ex.StarGate
import qualified Ex.Tintinnabuli
import qualified Ex.Wormhole
import qualified Ex.Zarathustra
import Control.Concurrent (myThreadId, throwTo)
import Control.Exception (AsyncException (UserInterrupt))
import Control.Monad (forM_)
import Music
import Music.Deck
import Music.Render
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import System.Posix.Signals (Handler (Catch), installHandler, sigHUP, sigTERM)
import Text.Read (readMaybe)

pieces :: [Piece]
pieces =
  [ Ex.DyadExpansion.piece
  , Ex.Tintinnabuli.piece
  , Ex.Chorale.piece
  , Ex.Zarathustra.piece
  , Ex.StarGate.piece
  , Ex.Profundo.piece
  , Ex.Wormhole.piece
  ]

usage :: String
usage =
  unlines
    [ "Usage:"
    , "  Music list                        list the pieces"
    , "  Music ports                       list MIDI ports you can play to"
    , "  Music play  PIECE [OPTIONS]       play in real time"
    , "  Music mini  NOTATION [OPTIONS]    play mini-notation round and round, as \"c'maj [e g] <a b>*2\""
    , "  Music print PIECE [OPTIONS]       print the notes instead"
    , "  Music render PIECE [OPTIONS]      write PIECE.mid and a normalised PIECE.wav"
    , "  Music deck [DECK OPTIONS]         play from a Stream Deck, through PowerDeck"
    , ""
    , "Options:"
    , "  --bpm N        tempo in quarter notes per minute"
    , "  --soundfont F  .sf2 to take instruments from (default SGM, else FluidR3)"
    , "  --midi         play over MIDI, or render with FluidSynth, not with SuperCollider"
    , "  --port P       the same, to \"client:port\" or part of a port name (e.g. fluid)"
    , "  --until T      stop at T whole notes (e.g. 8 or 33/4)"
    , "  --velocity V   MIDI velocity, 1-127"
    , "  --reverb R     reverb amount, 0-127"
    , ""
    , "Mini options:"
    , "  --program N    General MIDI instrument, 0-127 (default 0, piano)"
    , "  --print        print the notes instead"
    , ""
    , "Render options:"
    , "  --out FILE         WAV file to write (default PIECE.wav)"
    , "  --midi-only        only write the .mid file"
    , ""
    , "Deck options:"
    , "  --program N    General MIDI instrument for the notes, 0-127 (default 0, piano)"
    , "  --soundfont F, --midi and --port P as above"
    ]

main :: IO ()
main = do
  -- Stopped by systemd or @kill@, or with its terminal closed, it should fall silent
  -- just as after Ctrl-C.
  me <- myThreadId
  forM_ [sigTERM, sigHUP] $ \s -> installHandler s (Catch (throwTo me UserInterrupt)) Nothing
  args <- getArgs
  case args of
    ["list"] -> mapM_ describe pieces
    ["ports"] -> showPorts
    "deck" : opts -> either (\err -> die' (err <> "\n" <> usage)) deck (deckOpts opts defaultDeck)
    "play" : name : opts -> withPiece name opts playWith
    "mini" : text : opts -> do
      let (program, opts1) = takeOpt "--program" opts
          instrument' = maybe (Right 0) (readArg "--program") program
          run = if "--print" `elem` opts1 then printNotes else playWith
      case (,,) <$> (mini text :: Either String (Pattern (Note 12))) <*> instrument' <*> parseOpts (filter (/= "--print") opts1) defaultConfig of
        Right (music, n, cfg) -> run cfg {cfgPrograms = [max 0 (min 127 n)]} music
        Left err -> die' err
    "print" : name : opts -> withPiece name opts printNotes
    "render" : name : opts -> do
      let (out, opts1) = takeOpt "--out" opts
          midiOnly = "--midi-only" `elem` opts1
          rest' = filter (/= "--midi-only") opts1
      withPiece name rest' $ \cfg music -> do
        let midiPath = name <> ".mid"
            wavPath = maybe (name <> ".wav") id out
        if midiOnly
          then writeMidiFile cfg midiPath music >> putStrLn ("Wrote " <> midiPath)
          else renderPiece defaultRender cfg midiPath wavPath music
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

deck :: DeckConfig -> IO ()
deck cfg = do
  hSetBuffering stdout LineBuffering
  runDeck cfg pieces

deckOpts :: [String] -> DeckConfig -> Either String DeckConfig
deckOpts [] cfg = Right cfg
deckOpts ("--port" : v : more) cfg = deckOpts more cfg {deckSynth = Midi, deckPort = Just v}
deckOpts ("--midi" : more) cfg = deckOpts more cfg {deckSynth = Midi}
deckOpts ("--soundfont" : v : more) cfg = deckOpts more cfg {deckSoundfont = Just v}
deckOpts ("--program" : v : more) cfg = do
  n <- readArg "--program" v
  deckOpts more cfg {deckProgram = max 0 (min 127 n)}
deckOpts (o : _) _ = Left ("Unknown option " <> o)

parseOpts :: [String] -> PlayConfig -> Either String PlayConfig
parseOpts [] cfg = Right cfg
parseOpts ("--bpm" : v : more) cfg = do
  bpm <- readArg "--bpm" v
  parseOpts more cfg {cfgTempo = bpm}
parseOpts ("--port" : v : more) cfg = parseOpts more cfg {cfgSynth = Midi, cfgPort = Just v}
parseOpts ("--midi" : more) cfg = parseOpts more cfg {cfgSynth = Midi}
parseOpts ("--soundfont" : v : more) cfg = parseOpts more cfg {cfgSoundfont = Just v}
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
