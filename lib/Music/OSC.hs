-- | Open Sound Control, as much of it as SuperCollider needs.
module Music.OSC
  ( Message (..)
  , Arg (..)
  , encodeMessage
  , encodeBundle
  , decodeMessage
  , TimeTag
  , ntpTime
  ) where

import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int32)
import Data.Word (Word32, Word64)
import GHC.Float (castWord32ToFloat)

data Message = Message String [Arg]
  deriving (Eq, Show)

data Arg
  = I Int
  | F Double -- ^ Sent with single precision
  | S String
  | Blob BS.ByteString
  deriving (Eq, Show)

-- | Seconds since 1900 in the upper half, and fractions of one in the lower.
type TimeTag = Word64

-- | From seconds since 1970.
ntpTime :: Double -> TimeTag
ntpTime t = round ((toRational t + 2208988800) * 4294967296)

encodeMessage :: Message -> BL.ByteString
encodeMessage (Message address args) =
  B.toLazyByteString (text address <> text (',' : fmap tag args) <> foldMap value args)
  where
    tag = \case I _ -> 'i'; F _ -> 'f'; S _ -> 's'; Blob _ -> 'b'
    value = \case
      I n -> B.int32BE (fromIntegral n)
      F x -> B.floatBE (realToFrac x)
      S s -> text s
      Blob b -> B.int32BE (fromIntegral (BS.length b)) <> B.byteString b <> zeros (negate (BS.length b) `mod` 4)
    -- Ends in at least one zero, and fills up words of four bytes.
    text s =
      let b = BL.toStrict (B.toLazyByteString (B.stringUtf8 s))
       in B.byteString b <> zeros (4 - BS.length b `mod` 4)
    zeros n = B.byteString (BS.replicate n 0)

-- | Messages to be carried out together, at a time.
encodeBundle :: TimeTag -> [Message] -> BL.ByteString
encodeBundle time messages =
  B.toLazyByteString (B.string7 "#bundle\0" <> B.word64BE time <> foldMap (element . encodeMessage) messages)
  where
    element m = B.int32BE (fromIntegral (BL.length m)) <> B.lazyByteString m

-- | A message with nothing in it but numbers and text. 'Nothing' if it is
-- something else.
decodeMessage :: BS.ByteString -> Maybe Message
decodeMessage bytes = do
  (address, rest) <- text bytes
  (tags, values) <- text rest
  case tags of
    ',' : ts -> Message address <$> args ts values
    _ -> Nothing
  where
    text b =
      let (s, more) = C.break (== '\0') b
          used = 4 * (BS.length s `div` 4 + 1)
       in if BS.null more then Nothing else Just (C.unpack s, BS.drop used b)
    args [] _ = Just []
    args (t : ts) b = case t of
      'i' | BS.length b >= 4 -> (I (fromIntegral (fromIntegral (word b) :: Int32)) :) <$> args ts (BS.drop 4 b)
      'f' | BS.length b >= 4 -> (F (realToFrac (castWord32ToFloat (word b))) :) <$> args ts (BS.drop 4 b)
      'd' | BS.length b >= 8 -> args ts (BS.drop 8 b)
      's' -> text b >>= \(s, more) -> (S s :) <$> args ts more
      _ -> Nothing
    word :: BS.ByteString -> Word32
    word = BS.foldl' (\n x -> n `shiftL` 8 .|. fromIntegral x) 0 . BS.take 4
