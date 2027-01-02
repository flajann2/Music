{-# LANGUAGE Arrows    #-}
{-# LANGUAGE DataKinds #-}

-- | A four-voice progression with automatic voice leading.
--
-- The plan is written as roots only (I IV V I vi ii V I). The three upper
-- voices find the smoothest path between chords with 'voiceLead'; the bass
-- takes the roots. Each voice then plays the current chord tone in its
-- own rhythmic shape, so the texture comes from rhythm, not from pitches
-- written out by hand.
module Ex.Chorale
  ( song
  , piece
  ) where

import Music

-- | Scale degrees of the chord roots, one per bar.
roots :: [Int]
roots = fmap noteDegree (spell "0 3 4 0 5 1 4 0" :: [Note 7])

-- | How the upper voices move: nothing for the first chord, then the
-- smoothest voice leading from each root to the next.
moves :: Horizontal (VoiceLeading 3 7)
moves = notes 1 (mempty : zipWith voiceLead roots (drop 1 roots))

song :: SF () (Vertical 4 (Event (Span (Note 12))))
song = proc _ -> do
  vl <- msumE <<< getHorizontal moves -< ()
  root <- hold 0 <<< getHorizontal (notes 1 roots) -< ()
  bar <- getHorizontal (notes 1 (() <$ roots)) -< ()

  let upper = applyVoiceLeading vl (chord triad) -- Vertical 3 (Note 7)
      bass = clampOctave (-10, -4) (Note root 0)
      satb =
        vec4 bass (getVoice 0 upper) (getVoice 1 upper) (getVoice 2 upper)
      onBar = fmap (\n -> applyScale diatonic n <$ bar) satb

  perVoice
    ( vec4
        (mopping 1 (meter "x")) -- bass: whole notes
        (mopping 1 (meter "x x")) -- halves
        (mopping 1 (meter "x x x@2")) -- slowing down
        (mopping 1 (meter "x@4 x@2 x x")) -- speeding up
    )
    -< onBar

piece :: Piece
piece =
  Piece
    { pieceName = "chorale"
    , pieceDescription = "I IV V I vi ii V I with automatic voice leading and rhythm shapes"
    , pieceTempo = 80
    , piecePrograms = [0]
    , pieceVelocity = 90
    , pieceReverb = 60
    , pieceMusic = song
    }
