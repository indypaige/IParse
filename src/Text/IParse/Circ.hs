module Text.IParse.Circ where

import Text.IParse.Internal
import Text.IParse.Iterator
import Control.Applicative
import Text.IParse.QCont
import Control.Arrow
import Data.Char

-- | A class of types that can answer to @Result@
class Answer e e' k where
  answer :: QCont (k a) e e' a -> Result e e' a

instance Answer e e' (Result e e') where
  answer = pass

-- | Lower a parser with an @Answer@ into a @Result@ parser
lower :: Answer e e' k
      => IParse (k (a, f t)) e e' (f t) a
      -> IParse (Result e e' (a, f t)) e e' (f t) a

lower (IParse p) = IParse \t -> liftQ (answer (p t))

-- | Repeatedly applies a parser using its previous successful result as input
--
-- Iteration stops when no further progress can be made
circ :: (Answer e e' k, Iter f t)
     => (IParse (k (a, f t)) e e' (f t) a -> IParse (k (a, f t)) e e' (f t) a)
     -> IParse (k (a, f t)) e e' (f t) a

circ f = IParse \t -> grow empty t t
  where
    change l r      = position l < position r
    grow seed old t = case pass (runIParse (lower (f seed)) t) of
                        Success (a, t') | change old t' -> grow (ret a t') t' t
                        _                               -> runIParse seed t
      where
        ret a b = IParse (const (pure (a, b)))

-- | Parser with any Iterator and an answer context with unified error types
type ParseAnswer' k e a b = forall f. (Iter f a, Answer e e k) => IParse (k (b, f a)) e e (f a) b

-- | Parser with any Iterator and an answer context with distinct error types
type ParseAnswer k e e' a b = forall f. (Iter f a, Answer e e' k) => IParse (k (b, f a)) e e' (f a) b

-- | Parser with any Iterator and any answer context
type ParseA e e' t a = forall f k. (Iter f t, Answer e e' k) => IParse (k (a, f t)) e e' (f t) a

-- | Parser with any Iterator, any answer context, and a unified error type
type ParseA' e t a = forall f k. (Iter f t, Answer e e k) => IParse (k (a, f t)) e e (f t) a

-- | Runs a parser with an answer context
doParseAnswer :: forall k e e' f t a. (Iter f t, Answer e e' k)
              => ParseAnswer k e e' t a
              -> f t
              -> Result e e' (a, f t)
              
doParseAnswer p s = answer (runIParse p s)

-- | Runs a parser with an answer context and unified error types
doParseAnswer' :: forall k e f t a. (Iter f t, Answer e e k)
               => ParseAnswer' k e t a
               -> f t
               -> Result e e (a, f t)

doParseAnswer' = doParseAnswer

-- | Runs a parser with any iterator and answer context
doParseA :: forall e e' f t a. Iter f t
         => ParseA e e' t a
         -> f t
         -> Result e e' (a, f t)

doParseA p s = answer (runIParse (p :: IParse (Result e e' (a, f t)) e e' (f t) a) s)

-- | Runs a parser with any iterator, answer context, and unified errors
doParseA' :: forall e f t a. Iter f t
          => ParseA' e t a
          -> f t
          -> Result e e (a, f t)

doParseA' = doParseA
