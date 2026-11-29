{-# LANGUAGE DataKinds #-}

-- | Tintinnabuli, after Arvo Pärt.
--
-- A stepwise melody (the M-voice) is shadowed by a T-voice that always
-- takes the nearest tone of the tonic triad strictly above it, over a
-- tonic drone. The harmony is one function on the scale hierarchy, not a
-- list of pitches: change 'key' and everything follows.
module Ex.Tintinnabuli
  ( song
  , piece
  , superior
  ) where

import Music

-- | A minor: the aeolian mode, moved down a minor third from C to A.
key :: Scale 7 12
key = transposeScale (-3) aeolian

-- | The nearest triad tone strictly above a melody note.
superior :: Note 7 -> Note 7
superior m =
  let j = degreeAbove triad m
      t = applyScale triad j
   in if t == natural m then applyScale triad (j + 1) else t

-- | Phrases that grow by one note, alternately falling from E and rising
-- back to it.
melody :: Horizontal (Note 7)
melody = foldMap (phrase . shape) [1 .. 8]
  where
    shape :: Int -> [Note 7]
    shape k
      | odd k = fmap fromIntegral [4, 3 .. 4 - k]
      | otherwise = fmap fromIntegral [4 - k .. 4]
    phrase xs = case reverse xs of
      [] -> mempty
      lastNote : earlier -> notes (1 / 4) (reverse earlier) <> hit (3 / 4) lastNote <> rest (1 / 4)

song :: Vertical 3 (Horizontal (Note 12))
song = fmap (fmap (applyScale key)) (vec3 drone melody (fmap superior melody))
  where
    drone = hit (durationH melody) (-7)

piece :: Piece
piece =
  Piece
    { pieceName = "tintinnabuli"
    , pieceDescription = "Tintinnabuli in A minor: melody, triad shadow, drone"
    , pieceTempo = 72
    , piecePrograms = [48, 0, 0] -- strings drone, piano voices
    , pieceVelocity = 90
    , pieceReverb = 80
    , pieceMusic = song
    }
