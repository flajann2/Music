-- | Real-time MIDI output through the ALSA sequencer (Linux).
--
-- Opens a sequencer client called e.g. @haskell-music@ with one output
-- port, which can be connected to any synth: FluidSynth, TiMidity, a
-- hardware port, or a DAW.
module Music.MIDI.ALSA
  ( Output
  , MidiPort (..)
  , openOutput
  , closeOutput
  , withOutput
  , outputAddress
  , listPorts
  , connectTo
  , sendShort
  ) where

import Control.Exception (bracket)
import Control.Monad (when)
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, nullPtr)

data HmOut

-- | An open sequencer client with one output port.
newtype Output = Output (Ptr HmOut)

-- | A port that can receive MIDI.
data MidiPort = MidiPort
  { portClient :: Int
  , portNumber :: Int
  , portClientName :: String
  , portName :: String
  }
  deriving (Eq, Show)

foreign import ccall safe "hm_open" c_open :: CString -> IO (Ptr HmOut)
foreign import ccall safe "hm_close" c_close :: Ptr HmOut -> IO ()
foreign import ccall unsafe "hm_client_id" c_clientId :: Ptr HmOut -> IO CInt
foreign import ccall safe "hm_connect" c_connect :: Ptr HmOut -> CInt -> CInt -> IO CInt
foreign import ccall safe "hm_list_ports" c_listPorts :: Ptr HmOut -> CString -> CInt -> IO CInt
foreign import ccall safe "hm_send" c_send :: Ptr HmOut -> CInt -> CInt -> CInt -> IO CInt

-- | Open a sequencer client with the given name.
openOutput :: String -> IO Output
openOutput name = do
  p <- withCString name c_open
  when (p == nullPtr) $
    ioError . userError $
      "Could not open the ALSA sequencer. Is the snd-seq kernel module loaded "
        <> "(sudo modprobe snd-seq) and can you access /dev/snd/seq?"
  pure (Output p)

closeOutput :: Output -> IO ()
closeOutput (Output p) = c_close p

withOutput :: String -> (Output -> IO a) -> IO a
withOutput name = bracket (openOutput name) closeOutput

-- | Our own address, as @client:port@ (the port is always 0).
outputAddress :: Output -> IO String
outputAddress (Output p) = do
  c <- c_clientId p
  pure (show c <> ":0")

-- | Every port on the system that accepts MIDI.
listPorts :: Output -> IO [MidiPort]
listPorts (Output p) = go 65536
  where
    go size = do
      (needed, text) <- allocaBytes size $ \buf -> do
        n <- c_listPorts p buf (fromIntegral size)
        t <- peekCString buf
        pure (fromIntegral n, t)
      if needed >= size then go (needed + 1) else pure (parse text)
    parse = foldr (\l acc -> maybe acc (: acc) (parseLine l)) [] . lines
    parseLine l = case splitOn '\t' l of
      [addr, cname, pname] -> case splitOn ':' addr of
        [c, n] | [(c', "")] <- reads c, [(n', "")] <- reads n ->
          Just (MidiPort c' n' cname pname)
        _ -> Nothing
      _ -> Nothing

splitOn :: Char -> String -> [String]
splitOn sep s = case break (== sep) s of
  (a, []) -> [a]
  (a, _ : rest) -> a : splitOn sep rest

-- | Connect our output to a port.
connectTo :: Output -> MidiPort -> IO ()
connectTo (Output p) port = do
  r <- c_connect p (fromIntegral (portClient port)) (fromIntegral (portNumber port))
  when (r < 0) $
    ioError . userError $
      "Could not connect to MIDI port "
        <> show (portClient port)
        <> ":"
        <> show (portNumber port)

-- | Send a channel message now: status byte (with channel), then up to two
-- data bytes.
sendShort :: Output -> Int -> Int -> Int -> IO ()
sendShort (Output p) status d1 d2 = do
  _ <- c_send p (fromIntegral status) (fromIntegral d1) (fromIntegral d2)
  pure ()
