{-# LANGUAGE Arrows    #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}

-- | Two voices that keep trading places and drifting apart.
--
-- Every half bar the harmony moves: alternately a smooth chord change
-- ('voiceLead') and an 'expand', where the voices swap pitch classes by
-- moving away from each other. Each voice is kept in its own register and
-- repeats its note in its own rhythm: eighths below, sixteenths above.
module Ex.DyadExpansion
  ( song
  , piece
  ) where

import Music

-- | The harmonic plan: 16 moves, one every half bar.
divergence :: Horizontal (VoiceLeading 2 7)
divergence = stimes 8 (phraseOf move 1 "smooth apart")
  where
    move = \case
      "smooth" -> Just (voiceLead 0 3)
      "apart" -> Just (expand 0 1)
      _ -> Nothing

song :: SF () (Vertical 2 (Event (Span (Note 12))))
song = proc _ -> do
  -- The key, as a function from scale degrees to chromatic notes. It
  -- never changes here, but any event could modulate it.
  key <- hold (applyScale diatonic) -< NoEvent

  -- Accumulate the voice leadings: at each moment, every move so far.
  moves <- getHorizontal divergence -< ()
  vl <- msumE -< moves

  -- One pulse per harmonic move, to sample the harmony on.
  beat <- getHorizontal (beats (1 / 2) "x!16" :: Horizontal ()) -< ()

  let dyad = applyVoiceLeading vl (chord triad) -- Vertical 2 (Note 7)
      registered = vec2 (clampOctave (-9, 0)) (clampOctave (0, 7)) <*> dyad
      onBeat = fmap (\n -> key n <$ beat) registered

  perVoice (vec2 (mopping (1 / 2) (meter "x!4")) (mopping (1 / 2) (meter "x!8")))
    -< onBeat

piece :: Piece
piece =
  Piece
    { pieceName = "dyads"
    , pieceDescription = "Dyad expansion: two voices swapping and drifting apart"
    , pieceTempo = 96
    , piecePrograms = [0]
    , pieceVelocity = 90
    , pieceReverb = 40
    , pieceMusic = song
    }
