module Text.IParse.Circ where

import Text.IParse.Internal
import Text.IParse.Iterator
import Control.Applicative
import Text.IParse.QCont
import Control.Arrow
import Data.Char

-- | Repeatedly applies a parser using its previous successful result as input
--
-- Iteration stops when no further progress can be made
circ :: Iter f t
     => (IParse (Result e e' (a, f t)) e e' (f t) a -> IParse (Result e e' (a, f t)) e e' (f t) a)
     -> IParse (Result e e' (a, f t)) e e' (f t) a

circ f = IParse \t -> grow empty t t
  where
    change l r      = position l < position r
    grow seed old t = case pass (runIParse (f seed) t) of
                        Success (a, t') | change old t' -> grow (ret a t') t' t
                        _                               -> runIParse seed t
      where
        ret a b = IParse (const (pure (a, b)))
