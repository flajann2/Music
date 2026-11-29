{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds           #-}

-- | Small helpers for reading type-level naturals at the value level.
module Music.Internal.Nat
  ( natInt
  , KnownNat
  , Nat
  ) where

import Data.Proxy (Proxy (..))
import GHC.TypeLits (KnownNat, Nat, natVal)

-- | The value of a type-level natural as an 'Int'.
--
-- > natInt @12 == 12
natInt :: forall n. KnownNat n => Int
natInt = fromIntegral (natVal (Proxy @n))
