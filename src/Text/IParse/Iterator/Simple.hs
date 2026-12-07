module Text.IParse.Iterator.Simple where

import Text.IParse.Iterator
import Text.IParse.Internal

-- | The simplest kind of Iterator
--
-- Tracks the position and remaining portion of the stream
data Simple a = Simple Int a
  deriving ( Functor
           , Show
           , Ord
           , Eq
           )

instance Iterator Simple where
  remaining (Simple _ a) = a
  position (Simple i _)  = i
  seek f (Simple i a)    = Simple (f i) a
