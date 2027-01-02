-- | The synths that play our pieces.
--
-- A note is a recording from a soundfont, shaped as the soundfont says. The
-- notes of a voice run into a 'voiceSynth', which has its loudness, and all
-- voices into a 'hallSynth', which adds the room and the chorus.
module Music.SuperCollider.Synths
  ( definitions
  , noteSynth
  , softNoteSynth
  , voiceSynth
  , hallSynth
  , recordingSynth
  ) where

import Control.Monad (foldM, forM)
import qualified Data.ByteString.Lazy as BL
import Data.List (transpose)
import Music.SuperCollider.Graph

noteSynth, softNoteSynth, voiceSynth, hallSynth, recordingSynth :: String
noteSynth = "music-note"
softNoteSynth = "music-note-soft" -- through a low-pass filter
voiceSynth = "music-voice"
hallSynth = "music-hall"
recordingSynth = "music-hall-recording" -- no limiter, as it is normalised later

definitions :: BL.ByteString
definitions =
  synthDefs
    [note noteSynth False, note softNoteSynth True, voice, hall hallSynth True, hall recordingSynth False]

note :: String -> Bool -> SynthDef
note name filtered = SynthDef name controls $ \c -> do
  gate <- c "gate"

  -- What moves the pitch and the filter
  swing <- lfo c "vibrato"
  wobble <- lfo c "lfo"
  bend <- join' [c "bendDelay", c "bendAttack", c "bendHold", c "bendDecay", c "bendSustain", c "bendRelease"] $
    \case [d, a, h, e, s, r] -> envelopeGen Control gate 0 0
            [Segment 0 d Straight, Segment 1 a Straight, Segment 1 h Straight, Segment s e Straight]
            [Segment 0 r Straight]
          _ -> pure 0
  ratio <- midiratio =<< pure swing .* c "vibratoPitch" .+ pure wobble .* c "lfoPitch" .+ pure bend .* c "bendPitch"

  -- Through the recording once, and then around the loop that follows it. The second
  -- phasor starts one step into the loop as the first one passes the beginning of it.
  -- How far it should have been is known then, and what is missing is added from there on.
  speed <- c "rate" .* pure ratio .* ugen "SampleDur" Once []
  from <- c "from"
  loopStart <- c "loopStart"
  loopEnd <- pure loopStart .+ c "loopLength"
  once <- ugen "Phasor" Audio [0, speed, from, 1e9, from]
  -- Nothing comes after the end of a recording, however long it may ring by its envelope
  _ <- ugen "FreeSelf" Control . pure =<< ugen "A2K" Control . pure =<< pure once .> c "end"
  past <- pure once .- pure loopStart
  looping <- pure past .> pure 0
  around <- ugen "Phasor" Audio [looping, speed, loopStart, loopEnd, loopStart]
  short <- ugen "Latch" Audio . (: [looping]) =<< pure past .- pure speed
  joined <- pure around .+ pure short
  place <- ugen "Select" Audio [looping, once, joined]
  buffer <- c "buffer"
  raw <- ugen "BufRd" Audio [buffer, place, 0, 4]

  toned <-
    if filtered
      then do
        shift <- pure wobble .* c "lfoCutoff" .+ pure bend .* c "bendCutoff"
        cutoff <- (midicps =<< c "cutoff" .+ pure shift) `atLeast` pure 20 `atMost` pure 18000
        sharpness <- c "rq"
        ugen "BLowPass" Audio [raw, cutoff, sharpness]
      else pure raw

  -- Loudness, over the life of the note
  shape <- join' [c "delay", c "attack", c "hold", c "decay", c "sustain", c "sustainCurve", c "release"] $
    \case [d, a, h, e, s, k, r] -> envelopeGen Audio gate 2 0
            [Segment 0 d Straight, Segment 1 a Straight, Segment 1 h Straight, Segment s e (Bent k)]
            [Segment 0 r (Bent (-11.5))]
          _ -> pure 0
  tremolo <- midiratio =<< pure wobble .* c "lfoVolume"
  loud <- pure toned .* pure shape .* c "amp" .* pure tremolo
  pan <- c "pan"
  sides <- ugens "Pan2" Audio 2 [loud, pan, 1]
  out <- c "out"
  _ <- ugens "OffsetOut" Audio 0 (out : sides)
  wet <- mapM (\s -> pure s .* c "reverb") sides
  send <- c "out" .+ pure 2
  swirl <- pure loud .* c "chorus"
  _ <- ugens "OffsetOut" Audio 0 (send : wet <> [swirl])
  pure ()
  where
    controls =
      [ ("out", 0), ("buffer", 0), ("gate", 1), ("amp", 1), ("pan", 0), ("reverb", 0), ("chorus", 0)
      , ("rate", 48000), ("from", 0), ("loopStart", 1e9), ("loopLength", 1), ("end", 1e9)
      , ("delay", 0), ("attack", 0.001), ("hold", 0), ("decay", 0), ("sustain", 1), ("sustainCurve", 0), ("release", 0.1)
      , ("cutoff", 135), ("rq", 1)
      , ("vibratoRate", 0), ("vibratoDelay", 0), ("vibratoPitch", 0)
      , ("lfoRate", 0), ("lfoDelay", 0), ("lfoPitch", 0), ("lfoCutoff", 0), ("lfoVolume", 0)
      , ("bendDelay", 0), ("bendAttack", 0), ("bendHold", 0), ("bendDecay", 0), ("bendSustain", 0), ("bendRelease", 0)
      , ("bendPitch", 0), ("bendCutoff", 0)
      ]
    join' gs k = sequence gs >>= k
    lfo c which = do
      speed <- c (which <> "Rate")
      wait <- c (which <> "Delay")
      wave <- ugen "LFTri" Control [speed, 0]
      begun <- envelopeGen Control 1 0 0 [Segment 0 wait Straight, Segment 1 0 Straight] []
      pure wave .* pure begun

-- | Loudness is squared, as MIDI synths do with expression: half of it is 12 dB
-- less. When the gate closes, it goes on for a while and then takes the whole
-- voice with it.
voice :: SynthDef
voice = SynthDef voiceSynth [("in", 0), ("out", 0), ("wet", 0), ("level", 1), ("smooth", 0.05), ("gate", 1), ("ring", 0)] $ \c -> do
  bus <- c "in"
  level <- c "level"
  smooth <- c "smooth"
  loud <- squared =<< ugen "VarLag" Control [level, smooth, level]
  gate <- c "gate"
  ring <- c "ring"
  life <- envelopeGen Control gate 14 1 [Segment 1 0 Straight] [Segment 1 ring Straight, Segment 0 0.25 Straight]
  gain <- pure loud .* pure life
  sides <- ugens "In" Audio 5 [bus]
  scaled <- mapM (\s -> pure s .* ugen "K2A" Audio [gain]) sides
  out <- c "out"
  wet <- c "wet"
  _ <- ugens "Out" Audio 0 (out : take 2 scaled)
  _ <- ugens "Out" Audio 0 (wet : drop 2 scaled)
  pure ()

hall :: String -> Bool -> SynthDef
hall name limited = SynthDef name [("in", 0), ("gain", 1), ("room", 0.95), ("damp", 0.1), ("wet", 2.8), ("thick", 3.5), ("gate", 1)] $ \c -> do
  bus <- c "in"
  signals <- ugens "In" Audio 5 [bus]
  room <- c "room"
  damp <- c "damp"
  -- Recordings may be a little off centre, and that would pile up in the room
  centred <- mapM (\s -> ugen "HPF" Audio [s, 20]) (take 2 (drop 2 signals))
  echo <- ugens "FreeVerb2" Audio 2 (centred <> [1, room, damp])
  -- Three copies that wander a few milliseconds behind, at the left, the right and
  -- in the middle
  copies <- forM (zip [0, 2.1, 4.2] [-0.8, 0.8, 0]) $ \(phase, place) -> do
    wander <- ugen "SinOsc" Control [0.3, Const phase]
    late <- pure 0.012 .+ pure wander .* pure 0.004
    copy <- sum' =<< mapM (\s -> ugen "DelayC" Audio [s, 0.05, late]) (drop 4 signals)
    ugens "Pan2" Audio 2 [copy, Const place, 1]
  chorus <- mapM sum' (transpose copies)
  gate <- c "gate"
  life <- envelopeGen Control gate 2 1 [Segment 1 0 Straight] [Segment 0 0.4 Straight]
  mixed <- mapM (\(dry, wet, thick) -> (pure dry .+ pure wet .* c "wet" .+ pure thick .* c "thick") .* c "gain" .* pure life) (zip3 (take 2 signals) echo chorus)
  out <- if limited then mapM (\s -> ugen "Limiter" Audio [s, 0.95, 0.002]) mixed else pure mixed
  _ <- ugens "Out" Audio 0 (0 : out)
  pure ()
  where
    sum' = foldM (\a b -> pure a .+ pure b) (Const 0)
