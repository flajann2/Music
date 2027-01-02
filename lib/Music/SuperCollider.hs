-- | Playing with SuperCollider.
--
-- This runs a @scsynth@ of its own, tells it over OSC what to play, and
-- stops it again, so there is nothing to start first. Instruments come from
-- a General MIDI soundfont: see "Music.SoundFont". Every note is sent a little
-- early with the time it is for, and SuperCollider puts it there to the sample.
module Music.SuperCollider
  ( withSuperCollider
  , renderScore
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.List (isInfixOf, sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTime)
import Music.OSC
import Music.SoundFont
import Music.SuperCollider.Synths
import Music.Synth
import Network.Socket
import qualified Network.Socket.ByteString as Net
import System.Directory
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.IO
import System.Process
import System.Timeout (timeout)

-- | How early notes are sent.
ahead :: Seconds
ahead = 0.3

-- | How long notes and the hall may ring once the music is over.
ringing :: Seconds
ringing = 4

-- | Where our messages go: to a server, or into a score. They are for a time, or
-- for right now.
data Server = Server
  { serverSend :: Maybe Seconds -> [Message] -> IO ()
  , serverSync :: IO () -- ^ Waits until it has done all we said
  , serverFont :: SoundFont
  , serverFolder :: FilePath -- ^ For recordings
  , serverIds :: IORef Int
  , serverBuses :: IORef Int
  , serverBuffers :: MVar (Map.Map Recording Int)
  }

-- | By its number, and the loop it was prepared for.
type Recording = (Int, Maybe (Int, Int))

newServer :: Maybe FilePath -> (Maybe Seconds -> [Message] -> IO ()) -> IO () -> IO Server
newServer wanted send sync = do
  font <- readSoundFont =<< findSoundFont (maybe usualSoundFonts pure wanted)
  size <- getFileSize (soundFontPath font)
  cache <- getXdgDirectory XdgCache "haskell-music"
  let folder = cache <> "/" <> reverse (takeWhile (/= '/') (reverse (soundFontPath font))) <> "-" <> show size
  createDirectoryIfMissing True folder
  Server send sync font folder <$> newIORef 1000 <*> newIORef firstBus <*> newMVar Map.empty

-- | Buses: 0 and 1 are what we hear. Then there are five for the hall, two as they
-- are, two for the reverb and one for the chorus, and then five for each voice in turn.
hallBus, firstBus, lastBus :: Int
hallBus = 16
firstBus = 32
lastBus = 1000

-- | Nodes that are always there: all the voices, and the hall after them.
voicesGroup, hallNode :: Int
voicesGroup = 1
hallNode = 2

-- | Say what the synths are, and open the hall.
open :: Server -> String -> Double -> IO ()
open server hall gain = do
  -- No complaints when a note is told to end that has already left
  serverSend server Nothing [Message "/error" [I 0], Message "/d_recv" [Blob (BL.toStrict definitions)]]
  serverSync server
  serverSend server Nothing
    [ Message "/g_new" [I voicesGroup, I 0, I 0]
    , Message "/s_new" ([S hall, I hallNode, I 1, I 0] <> controls [("in", fromIntegral hallBus), ("gain", gain)])
    ]

-- | Ends everything. SuperCollider 3.14.1 crashes as it quits if anything is left: it
-- forgets its plugins before it is done with what they made.
clear :: Message
clear = Message "/g_freeAll" [I 0]

controls :: [(String, Double)] -> [Arg]
controls = concatMap (\(name, x) -> [S name, F x])

synthOn :: Server -> String -> Synth
synthOn server name =
  Synth
    { synthName = name
    , synthAhead = ahead
    , synthPiece = newPart server Just
    , -- The time for these is always now, which is too late to put them in their place.
      synthKeys = newPart server (const Nothing)
    , synthRefresh = pure False
    }

newPart :: Server -> (Seconds -> Maybe Seconds) -> Setup -> IO Part
newPart server at setup = do
  let send = serverSend server
      velocity = max 1 (min 127 (setupVelocity setup))
      programs = IntMap.fromList [(p, zonesFor velocity (instrument (serverFont server) p)) | p <- setupPrograms setup]
      zonesOf = [IntMap.findWithDefault [] p programs | p <- setupPrograms setup]
  buffers <- load server [(zoneSample z, zoneLoop z) | z <- concat (IntMap.elems programs)]
  voices <- fmap (IntMap.fromList . zip [0 ..]) . forM zonesOf $ \zones -> do
    group <- newId server
    notes <- newId server
    node <- newId server
    bus <- atomicModifyIORef' (serverBuses server) $ \b -> (if b + 10 > lastBus then firstBus else b + 5, b)
    send Nothing
      [ Message "/g_new" [I group, I 0, I voicesGroup, I notes, I 0, I group]
      , Message "/s_new" ([S voiceSynth, I node, I 1, I group]
          <> controls [("in", fromIntegral bus), ("out", fromIntegral hallBus), ("wet", fromIntegral (hallBus + 2))])
      ]
    pure (zones, notes, node, bus)
  held <- newHeld
  let voice v act = maybe (pure ()) act (IntMap.lookup v voices)
      end time nodes = send time [Message "/n_set" [I n, S "gate", F 0] | n <- nodes]
      finish time ring = send time
        [Message "/n_set" ([I node] <> controls [("ring", ring), ("gate", 0)]) | (_, _, node, _) <- IntMap.elems voices]
  pure Part
    { partOn = \t v pitch -> voice v $ \(zones, notes, _, bus) -> do
        let tones = mapMaybe (tone velocity pitch) zones
        ids <- mapM (const (newId server)) tones
        press held (v, pitch) ids >>= mapM_ (end (at t))
        unless (null tones) $ send (at t)
          [ start i notes bus (fromMaybe 0 (Map.lookup (sampleNumber (toneSample s), toneLoop s) buffers)) reverb s
          | (i, s) <- zip ids tones ]
    , partOff = \t v pitch -> release held (v, pitch) >>= mapM_ (end (at t))
    , partLevel = \t v x -> voice v $ \(_, _, node, _) -> send (at t) [Message "/n_set" (I node : controls [("level", x)])]
    , partFinish = \t -> do
        releaseAll held >>= mapM_ (end (at t) . snd)
        finish (at t) ringing
    , partStop = finish Nothing 0
    }
  where
    -- A fifth at most, as MIDI synths have it.
    reverb = 0.2 * fromIntegral (max 0 (min 127 (setupReverb setup))) / 127

newId :: Server -> IO Int
newId server = atomicModifyIORef' (serverIds server) (\n -> (n + 1, n))

-- | The message that starts a note: node, group, bus, buffer.
start :: Int -> Int -> Int -> Int -> Double -> Tone -> Message
start node group bus buffer reverb t =
  Message "/s_new" $
    [S (maybe noteSynth (const softNoteSynth) (toneCutoff t)), I node, I 0, I group]
      <> controls
        ( [ ("out", fromIntegral bus), ("buffer", fromIntegral buffer)
          , ("amp", toneAmp t * 10 ** (negate (maybe 0 snd (toneCutoff t)) / 40)) -- resonance is loud
          , ("pan", tonePan t), ("reverb", reverb + toneReverb t), ("chorus", toneChorus t)
          , ("rate", toneRate t), ("from", fromIntegral (toneFrom t))
          , ("delay", delay), ("attack", attack), ("hold", hold)
          , -- The time is for all of 100 dB, and this goes down only so far.
            ("decay", decay * drop' / 100), ("sustain", 10 ** (negate drop' / 20)), ("sustainCurve", negate drop' / 20 * log 10)
          , ("release", max 0.005 rel)
          ]
            <> maybe [("end", fromIntegral (sampleLength (toneSample t)))] (\(a, b) -> [("loopStart", fromIntegral b), ("loopLength", fromIntegral (b - a))]) (toneLoop t)
            <> [x | Just (c, q) <- [toneCutoff t], x <- [("cutoff", c), ("rq", 10 ** (negate (q - 3) / 20))]]
            <> moving (toneVibratoPitch t /= 0) (let (d, hz) = toneVibrato t in
                 [("vibratoDelay", d), ("vibratoRate", hz), ("vibratoPitch", toneVibratoPitch t)])
            <> moving (any (/= 0) [toneLfoPitch t, toneLfoCutoff t, toneLfoVolume t]) (let (d, hz) = toneLfo t in
                 [ ("lfoDelay", d), ("lfoRate", hz), ("lfoPitch", toneLfoPitch t), ("lfoCutoff", toneLfoCutoff t)
                 , -- Semitones have the same sound as 12 to a doubling, and 6 dB to that.
                   ("lfoVolume", 2 * toneLfoVolume t) ])
            <> moving (toneBendPitch t /= 0 || toneBendCutoff t /= 0) (let (d, a, h, e, s, r) = toneBend t in
                 [ ("bendDelay", d), ("bendAttack", a), ("bendHold", h), ("bendDecay", e * (1 - s)), ("bendSustain", s)
                 , ("bendRelease", r), ("bendPitch", toneBendPitch t), ("bendCutoff", toneBendCutoff t) ])
        )
  where
    (delay, attack, hold, decay, drop', rel) = toneEnvelope t
    moving yes xs = if yes then xs else []

-- | Have recordings loaded, unless they are, and say which buffers they are in.
load :: Server -> [(Sample, Maybe (Int, Int))] -> IO (Map.Map Recording Int)
load server samples = modifyMVar (serverBuffers server) $ \there -> do
  let absent = Map.elems (Map.fromList [((sampleNumber s, loop), (s, loop)) | (s, loop) <- samples] `Map.difference` there)
      new = zip [Map.size there ..] absent
  forM_ (inTens new) $ \some -> do
    forM_ some $ \(buffer, (s, loop)) -> do
      let path = serverFolder server <> "/" <> show (sampleNumber s) <> maybe "" (\(a, b) -> "-" <> show a <> "-" <> show b) loop <> ".wav"
      known <- doesFileExist path
      unless known $ do
        -- Whole or not at all, also with two of us at it
        (part, h) <- openBinaryTempFile (serverFolder server) "part.wav"
        hClose h
        writeSample (serverFont server) s loop part
        renameFile part path
      serverSend server Nothing [Message "/b_allocRead" [I buffer, S path, I 0, I 0]]
    serverSync server
  let now = Map.union there (Map.fromList [((sampleNumber s, loop), buffer) | (buffer, (s, loop)) <- new])
  pure (now, now)
  where
    inTens [] = []
    inTens xs = let (a, b) = splitAt 10 xs in a : inTens b

------------------------------------------------------------------------------
-- Live

-- | Start a server, with instruments from a soundfont or else from the usual one,
-- and stop it in the end. What was played may ring out first, unless it was
-- interrupted.
--
-- It asks for blocks of so many samples. Large ones keep the sound whole when there is
-- much to do, and small ones answer a key sooner. Notes of a piece are on time with either.
withSuperCollider :: Int -> Maybe FilePath -> (Synth -> IO a) -> IO a
withSuperCollider block wanted act = do
  font <- findSoundFont (maybe usualSoundFonts pure wanted)
  bracket (socket AF_INET Datagram defaultProtocol) close $ \sock -> do
    bind sock (SockAddrInet 0 local)
    port <- freePort
    connect sock (SockAddrInet port local)
    tmp <- getTemporaryDirectory
    bracket (openTempFile tmp "haskell-music-scsynth.log") (\(path, h) -> hClose h >> removeFile path) $ \(logPath, logFile) ->
      bracket (launch block port logFile) terminate $ \process -> do
        let complain why = do
              said <- readFile logPath
              ioError (userError (why <> "\n" <> unlines (lastOf 15 (lines said))))
        awake <- waitFor 100 sock process
        unless awake $ complain "SuperCollider did not start. Is PipeWire running, with pipewire-jack installed? It said:"
        connectSpeakers port
        syncs <- newMVar (0 :: Int)
        let transmit = Net.sendAll sock . BL.toStrict
            send Nothing messages = mapM_ (transmit . encodeMessage) messages
            send (Just t) messages = do
              -- Its clock is the time of day, and ours is not.
              offset <- (-) <$> (realToFrac <$> getPOSIXTime) <*> getMonotonicTime
              transmit (encodeBundle (ntpTime (t + offset)) messages)
            sync = modifyMVar_ syncs $ \n -> do
              transmit (encodeMessage (Message "/sync" [I n]))
              done <- timeout 60000000 (listenFor sock (== Message "/synced" [I n]))
              when (done == Nothing) $ complain "SuperCollider does not answer. It said:"
              pure (n + 1)
        server <- newServer (Just font) send sync
        open server hallSynth liveGain
        let fade = do
              send Nothing [Message "/n_set" [I hallNode, S "gate", F 0]]
              threadDelay 450000
              send Nothing [clear, Message "/quit" []]
        result <- act (synthOn server "SuperCollider") `onException` fade
        threadDelay (round (ringing * 1e6)) `onException` fade
        fade
        pure result
  where
    local = tupleToHostAddress (127, 0, 0, 1)
    freePort = bracket (socket AF_INET Datagram defaultProtocol) close $ \s -> do
      bind s (SockAddrInet 0 local)
      socketPort s
    terminate process = do
      gone <- timeout 1000000 (waitForProcess process)
      when (gone == Nothing) $ terminateProcess process >> void (waitForProcess process)

    -- Ten times a second, for so many times
    waitFor :: Int -> Socket -> ProcessHandle -> IO Bool
    waitFor 0 _ _ = pure False
    waitFor n sock process = getProcessExitCode process >>= \case
      Just _ -> pure False
      Nothing -> do
        -- Refused for as long as nobody is there
        answer <- try $ do
          Net.sendAll sock (BL.toStrict (encodeMessage (Message "/status" [])))
          timeout 100000 (listenFor sock (\(Message name _) -> name == "/status.reply"))
        case answer of
          Right (Just ()) -> pure True
          Right Nothing -> waitFor (n - 1) sock process
          Left e -> const (threadDelay 100000 >> waitFor (n - 1) sock process) (e :: IOException)

-- | Headroom for the loudest moment of the pieces.
liveGain :: Double
liveGain = 0.21

listenFor :: Socket -> (Message -> Bool) -> IO ()
listenFor sock wanted = do
  said <- decodeMessage <$> Net.recv sock 65536
  unless (maybe False wanted said) (listenFor sock wanted)

-- | Away from our terminal, so that Ctrl-C reaches only us and the music can fade.
launch :: Int -> PortNumber -> Handle -> IO ProcessHandle
launch block port logFile = do
  environment <- getEnvironment
  viaPipeWire <- usesPipeWire
  let args =
        [ "-u", show port, "-B", "127.0.0.1", "-i", "0", "-o", "2", "-H", clientName port
        , "-b", "4096", "-n", "8192", "-m", "65536", "-D", "0", "-R", "0" ]
      (command, args') = if viaPipeWire then ("pw-jack", "scsynth" : args) else ("scsynth", args)
      settings = [("PIPEWIRE_LATENCY", show block <> "/48000") | Nothing <- [lookup "PIPEWIRE_LATENCY" environment]]
  started <- try $ createProcess (proc command args')
    { std_in = NoStream, std_out = UseHandle logFile, std_err = UseHandle logFile
    , env = Just (settings <> environment), create_group = True }
  case started of
    Right (_, _, _, process) -> pure process
    Left e -> ioError (userError (missing (e :: IOException)))

missing :: IOException -> String
missing e = "Could not run scsynth. Is SuperCollider installed (aura -S supercollider)?\n" <> show e

-- | PipeWire plays for JACK clients through a library that this puts in its place.
usesPipeWire :: IO Bool
usesPipeWire = do
  script <- findExecutable "pw-jack"
  runtime <- lookup "XDG_RUNTIME_DIR" <$> getEnvironment
  running <- maybe (pure False) (\d -> doesPathExist (d <> "/pipewire-0")) runtime
  pure (running && script /= Nothing)

clientName :: PortNumber -> String
clientName port = "haskell-music-" <> show port

-- | JACK clients are not connected to anything by themselves.
connectSpeakers :: PortNumber -> IO ()
connectSpeakers port = do
  viaPipeWire <- usesPipeWire
  if viaPipeWire
    then do
      speakers <- filter (/= '\n') <$> run "pactl" ["get-default-sink"]
      inputs <- lines <$> run "pw-link" ["-i"]
      link "pw-link" (filter ((speakers <> ":playback_") `isInfixOf`) inputs)
    else run "jack_lsp" ["-p"] >>= link "jack_connect" . filter ("system:playback_" `isInfixOf`) . lines
  where
    link command inputs =
      forM_ (zip [1 :: Int, 2] (take 2 (if length inputs == 1 then cycle inputs else inputs))) $ \(n, input) ->
        run command [clientName port <> ":out_" <> show n, input]
    run command args = do
      r <- try (readProcessWithExitCode command args "")
      pure $ case r of
        Right (ExitSuccess, out, _) -> out
        Right _ -> ""
        Left e -> const "" (e :: IOException)

lastOf :: Int -> [a] -> [a]
lastOf n xs = drop (length xs - n) xs

------------------------------------------------------------------------------
-- Not live

-- | Have a server work through a whole piece as fast as it can, into a WAV file
-- of 32-bit floats. The action plays it, without waiting, on a clock that
-- begins at 0, and says when it ends.
renderScore :: Maybe FilePath -> Int -> FilePath -> (Synth -> IO Seconds) -> IO ()
renderScore font rate path play = do
  score <- newIORef []
  let send t messages = modifyIORef' score ((fromMaybe 0 t, messages) :)
  server <- newServer font send (pure ())
  open server recordingSynth 1
  end <- play (synthOn server "SuperCollider")
  send (Just (end + ringing)) [clear] -- it goes on until the last message
  bundles <- sortOn fst . reverse <$> readIORef score
  let scorePath = path <> ".osc"
      one (t, messages) = let b = encodeBundle (round (t * 4294967296)) messages in B.int32BE (fromIntegral (BL.length b)) <> B.lazyByteString b
  BL.writeFile scorePath (B.toLazyByteString (foldMap one bundles))
  r <- try $ readProcessWithExitCode "scsynth"
    ["-i", "0", "-o", "2", "-b", "4096", "-n", "8192", "-m", "65536", "-D", "0", "-N", scorePath, "_", path, show rate, "WAV", "float"] ""
  removeFile scorePath
  case r of
    Left e -> ioError (userError (missing e))
    Right (code, out, err) -> do
      there <- doesFileExist path
      empty <- if there then BS.null <$> withBinaryFile path ReadMode (`BS.hGet` 1) else pure True
      when (code /= ExitSuccess || empty) $
        ioError (userError ("SuperCollider failed (" <> show code <> "):\n" <> unlines (lastOf 15 (lines (out <> err)))))
