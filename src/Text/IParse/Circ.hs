module Text.IParse.Circ where

import Text.IParse.Internal
import Text.IParse.Iterator
import Control.Applicative
import Text.IParse.QCont
import Control.Arrow
import Data.Char

-- | A class of types that can answer to @Result@
class Answer a e e' k where
  answer :: QCont k e e' a -> Result e e' a

instance Answer a e e' (Result e e' a) where
  answer = pass

-- | Lower a parser with an @Answer@ into a @Result@ parser
lower :: Answer (a, f t) e e' k
      => IParse k e e' (f t) a -> IParse (Result e e' (a, f t)) e e' (f t) a

lower (IParse p) = IParse \t -> liftQ (answer (p t))

-- | Repeatedly applies a parser using its previous successful result as input
--
-- Iteration stops when no further progress can be made
circ :: (Answer (a, f t) e e' k, Iter f t)
     => (IParse l e e' (f t) a -> IParse k e e' (f t) a)
     -> IParse l e e' (f t) a

circ f = IParse \t -> grow empty t t
  where
    change l r      = position l < position r
    grow seed old t = case pass (runIParse (lower (f seed)) t) of
                        Success (a, t') | change old t' -> grow (ret a t') t' t
                        _                               -> runIParse seed t
      where
        ret a b = IParse (const (pure (a, b)))

-- | Parser with an answer context
type IParseAnswer k e e' t a = Answer (a, t) e e' k => IParse k e e' t a

-- | Parser with an answer context and unified error types
type IParseAnswer' k e t a = Answer (a, t) e e k => IParse k e e t a

-- | Parser with any Iterator and an answer context with unified error types
type ParseAnswer' k e a b = forall f. (Iter f a, Answer (b, f a) e e k) => IParse k e e (f a) b

-- | Parser with any Iterator and an answer context with distinct error types
type ParseAnswer k e e' a b = forall f. (Iter f a, Answer (b, f a) e e' k) => IParse k e e' (f a) b

-- | Parser with any answer context and a unified error type
type AParser' e t a = forall k. Answer (a, t) e e k => IParse k e e t a

-- | Parser with any answer context
type AParser e e' t a = forall k. Answer (a, t) e e' k => IParse k e e' t a

-- | Parser with any Iterator and any answer context
type ParseA e e' t a = forall f k. (Iter f t, Answer (a, f t) e e' k) => IParse k e e' (f t) a

-- | Parser with any Iterator, any answer context, and a unified error type
type ParseA' e t a = forall f k. (Iter f t, Answer (a, f t) e e k) => IParse k e e (f t) a

-- | Runs a parser with an answer context
doParseAnswer :: IParseAnswer (Result e e' (a, t)) e e' t a
              -> t
              -> Result e e' (a, t)
doParseAnswer p s = answer (runIParse p s)

-- | Runs a parser with an answer context and unified error types
doParseAnswer' :: IParseAnswer' (Result e e (a, t)) e t a
               -> t
               -> Result e e (a, t)
doParseAnswer' = doParseAnswer

-- | Runs a parser with any answer context
doAParse :: forall e e' t a. AParser e e' t a
         -> t
         -> Result e e' (a, t)
doAParse p s = answer (runIParse (p :: IParse (Result e e' (a, t)) e e' t a) s)

-- | Runs a parser with any answer context and unified error types
doAParse' :: forall e t a. AParser' e t a
          -> t
          -> Result e e (a, t)
doAParse' = doAParse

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
