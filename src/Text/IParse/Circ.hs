module Text.IParse.Circ where

import Text.IParse.Iterator.Simple
import Text.IParse.Internal
import Text.IParse.Iterator
import Control.Applicative
import Text.IParse.Stream
import Text.IParse.QCont
import Data.Text (Text)
import Control.Arrow
import Data.Char

-- | Repeatedly applies a parser using its previous successful result as input
--
-- Iteration stops when no further progress can be made
circ :: Iter f t
     => (IParse k e e' (f t) a -> IParse k e e' (f t) a)
     -> IParse k e e' (f t) a

circ f = IParse \t -> grow empty Nothing t
  where
    change l r = position l < position r
    ret a b    = IParse (const (pure (a, b)))

    grow seed best t = QCont \h n i j ->
      let
        none = case best of
          Just (a, old) -> h (a, old)
          Nothing       -> n

        succ ~(a, t') = case best of
                          Just (b, old) | not (change old t') -> none
                          _                                   -> runQCont (grow (ret a t') (Just (a, t')) t) h n i j

      in runQCont candidate succ none i j
      where
        candidate = runIParse (f seed) t
