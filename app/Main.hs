module Main (main) where

import qualified Ex.Chorale
import qualified Ex.DyadExpansion
import qualified Ex.StarGate
import qualified Ex.Tintinnabuli
import qualified Ex.Zarathustra
import Music
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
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
    , ""
    , "Options:"
    , "  --bpm N        tempo in quarter notes per minute"
    , "  --port P       \"client:port\" or part of a port name (e.g. fluid)"
    , "  --until T      stop at T whole notes (e.g. 8 or 33/4)"
    , "  --velocity V   MIDI velocity, 1-127"
    , "  --reverb R     reverb amount, 0-127"
    ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["list"] -> mapM_ describe pieces
    ["ports"] -> showPorts
    "play" : name : opts -> withPiece name opts playWith
    "print" : name : opts -> withPiece name opts printNotes
    _ -> putStr usage
  where
    describe p = putStrLn (pad 14 (pieceName p) <> pieceDescription p)
    pad n s = s <> replicate (n - length s) ' '

withPiece :: String -> [String] -> (forall a. Playable a => PlayConfig -> a -> IO ()) -> IO ()
withPiece name opts run =
  case filter ((== name) . pieceName) pieces of
    Piece {pieceTempo = tempo, piecePrograms = progs, pieceVelocity = vel, pieceReverb = verb, pieceMusic = music} : _ -> do
      let base = defaultConfig {cfgTempo = tempo, cfgPrograms = progs, cfgVelocity = vel, cfgReverb = verb}
      case parseOpts opts base of
        Right cfg -> run cfg music
        Left err -> die' (err <> "\n" <> usage)
    [] -> die' ("Unknown piece " <> show name <> ". Try: Music list")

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
