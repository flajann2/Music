-- | Signal functions: the arrow that @proc@ blocks are written in.
module Music.FRP.SF
  ( SF (..)
  , observe
  , events
  ) where

import Control.Applicative (liftA2)
import Control.Arrow
import Control.Category
import Music.FRP.Event
import Music.FRP.Signal
import Music.FRP.Time
import Prelude hiding (id, (.))

-- | A signal function transforms a whole signal at once.
--
-- Because it sees the entire signal, an 'SF' is /acausal/: like a composer
-- with the whole score in front of them, it may look ahead at what is
-- coming (see 'Music.FRP.withNext').
newtype SF a b = SF
  { runSF :: Signal a -> Signal b
  }

instance Category SF where
  id = SF id
  SF g . SF f = SF (g . f)

instance Arrow SF where
  arr f = SF (fmap f)
  first (SF f) = SF $ \s -> liftA2 (,) (f (fmap fst s)) (fmap snd s)
  second (SF f) = SF $ \s -> liftA2 (,) (fmap fst s) (f (fmap snd s))
  SF f *** SF g = SF $ \s -> liftA2 (,) (f (fmap fst s)) (g (fmap snd s))
  SF f &&& SF g = SF $ \s -> liftA2 (,) (f s) (g s)

instance Functor (SF a) where
  fmap f (SF g) = SF (fmap f . g)

instance Applicative (SF a) where
  pure b = SF (const (pure b))
  liftA2 f (SF g) (SF h) = SF $ \s -> liftA2 f (g s) (h s)
  sf <*> sa = liftA2 id sf sa

-- | Run in parallel and combine pointwise.
instance Semigroup b => Semigroup (SF a b) where
  (<>) = liftA2 (<>)

instance Monoid b => Monoid (SF a b) where
  mempty = pure mempty

-- | Run a closed signal function (one that needs no input).
observe :: SF () a -> Signal a
observe sf = runSF sf (pure ())

-- | Every occurrence of a closed event stream, in time order.
events :: SF () (Event a) -> [(Time, a)]
events = occurrences . observe
