-- | Standard MIDI Files.
--
-- Writes exactly what 'Music.Play.playWith' would send over MIDI, as a type-1 MIDI
-- file: a tempo track plus one track per voice, with the same channels,
-- programs, velocity, reverb send and expression swells. The file opens in
-- any DAW or notation program, and FluidSynth can render it to audio
-- faster than real time.
module Music.MIDI.File
  ( writeMidiFile
  , midiFileBytes
  , ticksPerQuarter
  , vlq
  ) where

import Data.Bits (shiftR, (.&.), (.|.))
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Word (Word8)
import Music.FRP.Time
import Music.Play

-- | Time resolution of the file.
ticksPerQuarter :: Int
ticksPerQuarter = 480

-- | Seconds of silence left after the last note, so reverb can ring out.
tailSeconds :: Double
tailSeconds = 3

-- | A channel event at a tick. Lower priority sorts first at equal ticks:
-- setup, then note-offs, then controllers, then note-ons.
data Ev = Ev
  { evTick :: Int
  , evPriority :: Int
  , evChannel :: Int
  , evMsg :: Msg
  }

data Msg
  = On Int Int -- pitch, velocity
  | Off Int
  | Raw [Word8]

toTick :: Time -> Int
toTick t = round (t * 4 * fromIntegral ticksPerQuarter)

-- | Write a piece to a @.mid@ file. The piece must end (or be limited
-- with 'cfgUntil').
writeMidiFile :: Playable a => PlayConfig -> FilePath -> a -> IO ()
writeMidiFile cfg path music = BL.writeFile path (midiFileBytes cfg music)

midiFileBytes :: Playable a => PlayConfig -> a -> BL.ByteString
midiFileBytes cfg music =
  B.toLazyByteString $
    header (1 + Map.size tracks)
      <> chunk "MTrk" (tempoTrack endTick)
      <> foldMap (chunk "MTrk" . channelTrack endTick) (Map.elems tracks)
  where
    nVoices = length (toVoices music)
    used = take nVoices channels
    clamp7 = max 0 . min 127

    setup =
      concat
        [ [ Ev 0 (-1) ch (Raw [0xC0 + w8 ch, w8 prog])
          , Ev 0 (-1) ch (Raw [0xB0 + w8 ch, 91, w8 (clamp7 (cfgReverb cfg))])
          , Ev 0 (-1) ch (Raw [0xB0 + w8 ch, 11, 127])
          ]
        | (ch, prog) <- zip used (programsFor cfg nVoices)
        ]

    performed =
      concat
        [ case action of
            Level x -> [Ev (toTick t) 1 ch (Raw [0xB0 + w8 ch, 11, w8 (clamp7 (round (127 * x)))])]
            Start s ->
              concat
                [ [ Ev (toTick t) 2 ch (On p (max 1 (clamp7 (cfgVelocity cfg))))
                  , Ev (toTick (t + soundDuration s)) 0 ch (Off p)
                  ]
                | p <- soundPitches s
                , p >= 0
                , p <= 127
                ]
        | (t, v, action) <- schedule cfg music
        , let ch = channels !! v
        ]

    events = restrike (sortOn (\e -> (evTick e, evPriority e)) (setup <> performed))

    -- Consing new events on the front keeps this linear; reverse after.
    tracks = fmap reverse (Map.fromListWith (<>) [(evChannel e, [e]) | e <- events])

    lastTick = foldr (max . evTick) 0 events
    endTick =
      lastTick + round (tailSeconds * cfgTempo cfg / 60 * fromIntegral ticksPerQuarter)

    -- Overlapping notes of the same pitch on one channel: re-strike on
    -- the second note-on, and only release on the last note-off, as the
    -- live player does.
    restrike = go Map.empty
      where
        go _ [] = []
        go held (e@(Ev _ _ ch (On p _)) : more) =
          let n = Map.findWithDefault 0 (ch, p) held
              strike = [e {evMsg = Off p} | n > 0]
           in strike <> (e : go (Map.insert (ch, p) (n + 1) held) more)
        go held (e@(Ev _ _ ch (Off p)) : more) =
          case Map.findWithDefault 0 (ch, p) held of
            n | n > 1 -> go (Map.insert (ch, p) (n - 1) held) more
            _ -> e : go (Map.delete (ch, p) held) more
        go held (e : more) = e : go held more

    header n =
      B.string7 "MThd"
        <> B.word32BE 6
        <> B.word16BE 1 -- format 1: simultaneous tracks
        <> B.word16BE (fromIntegral n)
        <> B.word16BE (fromIntegral ticksPerQuarter)

    tempoTrack end =
      let usPerQuarter = round (60000000 / cfgTempo cfg) :: Int
       in withDeltas
            [ (0, [0xFF, 0x51, 0x03, byte (usPerQuarter `shiftR` 16), byte (usPerQuarter `shiftR` 8), byte usPerQuarter])
            , (0, [0xFF, 0x58, 0x04, 4, 2, 24, 8]) -- 4/4
            , (end, endOfTrack)
            ]

    channelTrack end evs =
      withDeltas ([(evTick e, encode e) | e <- evs] <> [(end, endOfTrack)])

    encode e = case evMsg e of
      On p v -> [0x90 + w8 (evChannel e), w8 p, w8 v]
      Off p -> [0x80 + w8 (evChannel e), w8 p, 0]
      Raw bs -> bs

    endOfTrack = [0xFF, 0x2F, 0x00]

    withDeltas xs =
      mconcat
        [ foldMap B.word8 (vlq (t - prev) <> bs)
        | ((t, bs), prev) <- zip xs (0 : fmap fst xs)
        ]

    chunk tag body =
      let bytes = B.toLazyByteString body
       in B.string7 tag <> B.word32BE (fromIntegral (BL.length bytes)) <> B.lazyByteString bytes

    w8 :: Int -> Word8
    w8 = fromIntegral
    byte :: Int -> Word8
    byte x = fromIntegral (x .&. 0xFF)

-- | MIDI variable-length quantity: 7 bits per byte, most significant
-- first, high bit set on all but the last.
vlq :: Int -> [Word8]
vlq n0 = mark (reverse (groups (max 0 n0)))
  where
    groups n
      | n > 0x7F = fromIntegral (n .&. 0x7F) : groups (n `shiftR` 7)
      | otherwise = [fromIntegral n]
    mark [] = []
    mark [b] = [b]
    mark (b : bs) = (b .|. 0x80) : mark bs
