module Text.IParse.Iterator where

import qualified Text.IParse.Stream as Stream
import Text.IParse.Stream (Stream(..))
import Text.IParse.QCont (Result)
import Effectful.NonDet (NonDet)
import Prelude hiding (id, (.))
import Effectful.Error.Static
import Text.IParse.Internal
import Control.Applicative
import Text.IParse.QCont
import Control.Category
import Text.IParse.Span
import Control.Monad
import Effectful

-- | Iterable cursors
class Functor f => Iterator f where
  -- | Get the remaining portion of the stream
  remaining :: Stream a => f a -> a
  -- | Get the current position of the stream
  position  :: Stream a => f a -> Int
  -- | Modify the current position of the stream
  seek      :: Stream a => (Int -> Int) -> f a -> f a

-- | An iterator that contains a stream
type Iter f t = (Iterator f, Stream t)

-- | Modify an iterator's components
iter :: Iter f a => (Int -> Int) -> (a -> a) -> f a -> f a
iter f g = fmap g . seek f

-- | Get the next item from the iterator
next :: forall f a. Iter f a => f a -> Maybe (Item a, f a)
next f = do
  (x, xs) <- Stream.uncons (remaining f)
  pure (x, iter (+ Stream.length @a x) (const xs) f)

-- | Parse the next item in the iterator
token :: Iter f a => IParse k e e' (f a) (Item a)
token = IParse (liftMaybe . next)

-- | Matches a parser to its consumed input
match :: Iter f a
      => IParse k e e' (f a) b
      -> IParse k e e' (f a) (a, b)

match p = IParse \f -> do
  (a, f') <- runIParse p f
  pure ((Stream.taking (position f' - position f) (remaining f), a), f')

-- | Runs a parser and returns it's result along with the span of it's consumed input
spanned :: forall k e e' f a b. Iter f a
        => IParse k e e' (f a) b
        -> IParse k e e' (f a) (b, Span)

spanned p = do
  lo <- position <$> id
  (xs, x) <- match p
  let n = Stream.sfoldl (\n x -> n + Stream.length @a x) 0 xs
  pure (x, Span lo (lo + n))

-- | Returns the next item without consuming it
peek :: Iter f a => IParse k e e' (f a) (Maybe (Item a))
peek = IParse \f -> pure (fst <$> next f, f)

-- | Consumes the next item if it satisfies the given predicate
satisfy :: Iter f a => (Item a -> Bool) -> IParse k e e' (f a) (Item a)
satisfy f = token >>= \i -> if f i then pure i else empty

-- | Runs a parser and returns the input consumed
recognize :: Iter f a
          => IParse k e e' (f a) b
          -> IParse k e e' (f a) a

recognize = fmap fst . match

-- | Consumes the next item unless it satisfies the given predicate
anyItemBut :: Iter f a
           => (Item a -> Bool)
           -> IParse k e e' (f a) (Item a)
anyItemBut f = peek >>= \case
  Just x | f x -> empty
  _            -> token

-- | Runs a parser only if the next item does not satisfy the predicate
thenNot :: Iter f a
        => (Item a -> Bool)
        -> IParse k e e' (f a) b
        -> IParse k e e' (f a) b
thenNot f p = peek >>= \case
  Just x | f x -> empty
  _            -> p

-- | Takes items while the predicate holds true
takeWhile :: Iter f a
          => (Item a -> Bool)
          -> IParse k e e' (f a) [Item a]

takeWhile f = many (satisfy f)

-- | Takes items while the predicate holds true.
-- Requires at least one item to hold true
takeWhile1 :: Iter f a
          => (Item a -> Bool)
          -> IParse k e e' (f a) [Item a]
takeWhile1 f = some (satisfy f)

-- | Matches a sequence of items exactly
tokens :: (Iter f a, Eq (Item a))
       => [Item a]
       -> IParse k e e' (f a) [Item a]

tokens = mapM (satisfy . (==))

-- | Matches any one of the supplied items
oneOf :: (Iter f a, Eq (Item a))
      => [Item a]
      -> IParse k e e' (f a) (Item a)
oneOf = msum . fmap (satisfy . (==))

-- | Matches a single item
single :: (Iter f a, Eq (Item a))
       => Item a
       -> IParse k e e' (f a) (Item a)

single = satisfy . (==)

-- | Matches a single item within the inclusive range
range :: (Iter f a, Ord (Item a))
      => Item a
      -> Item a
      -> IParse k e e' (f a) (Item a)

range lo hi = satisfy \c -> lo <= c && c <= hi

-- | Parser with any Iterator and a unified error type
type Parse' k e a b = forall f. Iter f a => IParse' k e (f a) b

-- | Parser with any Iterator
type Parse k e e' a b = forall f. Iter f a => IParse k e e' (f a) b

-- | Parser with its iterator carried in the continuation, and unified error types
type ParseWith' e a b = forall f. Iter f a => IParse' (Result e e (b, f a)) e (f a) b

-- | Parser with its iterator carried in the continuation, and distinct error types
type ParseWith e e' a b = forall f. Iter f a => IParse (Result e e' (b, f a)) e e' (f a) b

-- | Pure parser with any Iterator
type ParsePure' k e a b = forall f. Iter f a => IParsePure' k e (f a) b

-- | Pure parser with any Iterator
type ParsePure k e e' a b = forall f. Iter f a => IParsePure k e e' (f a) b

-- | An effectful parser with any Iterator and a unified error type
--
-- When using this parser, @Result@ owns control flow
type ParseEff' k es e t a = IParse (Eff es (Result e e k)) e e t a

-- | An effectful parser with any Iterator and distinct recoverable and fatal errors
--
-- When using this parser, the effects own control flow using:
--
-- * @NonDet@
-- * @Error e@
-- * @Error e'@
type ParseEff k es e e' t a = IParse (Eff (NonDet : Error e : Error e' : es) k) e e' t a

-- | Runs a parser that carries it's iterator return its parsed result
doParseWith :: Iter f t
            => ParseWith e e' t a
            -> f t
            -> Result e e' a
doParseWith p s = fst <$> pass (runIParse p s)

doParseWith' :: Iter f t
           => ParseWith' e t a
           -> f t
           -> Result e e a
doParseWith' = doParseWith
