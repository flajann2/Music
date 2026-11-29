{-# LANGUAGE DerivingStrategies         #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE PatternSynonyms            #-}

-- | Discrete occurrences.
module Music.FRP.Event
  ( Event (Event, NoEvent)
  , eventToMaybe
  , maybeToEvent
  , event
  , isEvent
  ) where

import Control.Applicative (Alternative)

-- | A value that is present only at an instant.
--
-- A signal of @'Event' a@ is 'NoEvent' almost everywhere and @'Event' x@
-- exactly at the instants where something happens.
newtype Event a = MkEvent
  { eventToMaybe :: Maybe a
  }
  deriving stock (Eq, Ord, Functor, Foldable, Traversable)
  deriving newtype (Applicative, Monad, Alternative, Semigroup, Monoid)

{-# COMPLETE Event, NoEvent #-}

pattern Event :: a -> Event a
pattern Event a = MkEvent (Just a)

pattern NoEvent :: Event a
pattern NoEvent = MkEvent Nothing

instance Show a => Show (Event a) where
  showsPrec _ NoEvent = showString "NoEvent"
  showsPrec d (Event a) =
    showParen (d > 10) $ showString "Event " . showsPrec 11 a

maybeToEvent :: Maybe a -> Event a
maybeToEvent = MkEvent

-- | Case analysis, like 'maybe'.
event :: b -> (a -> b) -> Event a -> b
event b f = maybe b f . eventToMaybe

isEvent :: Event a -> Bool
isEvent = event False (const True)
