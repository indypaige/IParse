module Text.IParse.Cursor where

import qualified Text.IParse.Stream as Stream
import Text.IParse.Stream (Stream(..))
import Control.Lens hiding (uncons)
import Prelude hiding (id, (.))
import Control.Applicative
import Text.IParse.QCont
import Text.IParse.Span
import Control.Category
import Control.Monad
import Text.IParse

-- | A cursor tracking the current position and the remaining input
data Cursor t = Cursor
  { _cursorPos :: Int
  , _cursorRem :: t
  }

makeLenses ''Cursor

-- | Returns the position of the cursor
getPos :: IParse k e e' (Cursor t) Int
getPos = view cursorPos <$> id

-- | Runs a parser and returns the input consumed alongside its result
match :: Stream t
      => IParse k e e' (Cursor t) a
      -> IParse k e e' (Cursor t) (t, a)
match p = IParse \(Cursor pos input) -> do
  (a, Cursor end rest) <- runIParse p (Cursor pos input)
  pure ((Stream.taking (end - pos) input, a), Cursor end rest)

-- | Runs a parser and returns the input consumed
recognize :: Stream t
          => IParse k e e' (Cursor t) a
          -> IParse k e e' (Cursor t) t

recognize = fmap fst . match

-- | Runs a parser and returns it's result along with the span of it's consumed input
spanned :: forall k e e' t a. Stream t
        => IParse k e e' (Cursor t) a
        -> IParse k e e' (Cursor t) (a, Span)

spanned p = do
  lo <- getPos
  (xs, x) <- match p
  let n = Stream.sfoldl (\n x -> n + Stream.length @t x) 0 xs
  pure (x, Span lo (lo + n))

-- | Consumes and returns the next item in the input
token :: forall t k e e'. Stream t => IParse k e e' (Cursor t) (Item t)
token = IParse \(Cursor p t) -> case Stream.uncons t of
                       Nothing      -> empty
                       Just (x, xs) -> pure (x, Cursor (p + Stream.length @t x) xs)

-- | Returns the next item without consuming it
peek :: Stream t => IParse k e e' (Cursor t) (Maybe (Item t))
peek = IParse \c@(Cursor p t) -> pure (fst <$> uncons t, c)

-- | Consumes the next item if it satisfies the given predicate
satisfy :: Stream t => (Item t -> Bool) -> IParse k e e' (Cursor t) (Item t)
satisfy f = token >>= \i -> if f i then pure i else empty

-- | Applies a parser by the cursor's remainder
stream :: (t -> IParse k e e' (Cursor t) a) -> IParse k e e' (Cursor t) (Cursor a)
stream f = id >>= \c -> (($ c) . (cursorRem .~)) <$> f (view cursorRem c)

-- | Returns the mapped stream from @t@ to @a@
mapStream :: (t -> a) -> IParse k e e' (Cursor t) (Cursor a)
mapStream f = (cursorRem %~ f) <$> id

withStream :: a -> IParse k e e' (Cursor t) (Cursor a)
withStream t = (cursorRem .~ t) <$> id

-- | Map the inputs cursor
mapCursor :: (Cursor t -> Cursor t) -> IParse k e e' (Cursor t) ()
mapCursor f = IParse \c -> pure ((), f c)

-- | Reset the cursor position to zero
reset :: IParse k e e' (Cursor t) ()
reset = mapCursor (cursorPos .~ 0)

-- | Consumes the next item unless it satisfies the given predicate
anyItemBut :: Stream t
           => (Item t -> Bool)
           -> IParse k e e' (Cursor t) (Item t)
anyItemBut f = peek >>= \case
  Just x | f x -> empty
  _            -> token

-- | Runs a parser only if the next item does not satisfy the predicate
thenNot :: Stream t
        => (Item t -> Bool)
        -> IParse k e e' (Cursor t) a
        -> IParse k e e' (Cursor t) a
thenNot f p = peek >>= \case
  Just x | f x -> empty
  _            -> p

-- | Takes items while the predicate holds true
takeWhile :: Stream t
          => (Item t -> Bool)
          -> IParse k e e' (Cursor t) [Item t]

takeWhile f = many (satisfy f)

-- | Takes items while the predicate holds true.
-- Requires at least one item to hold true
takeWhile1 :: Stream t
          => (Item t -> Bool)
          -> IParse k e e' (Cursor t) [Item t]
takeWhile1 f = some (satisfy f)

-- | Matches a sequence of items exactly
tokens :: (Stream t, Eq (Item t))
       => [Item t]
       -> IParse k e e' (Cursor t) [Item t]

tokens = mapM (satisfy . (==))

-- | Matches any one of the supplied items
oneOf :: (Stream t, Eq (Item t))
      => [Item t]
      -> IParse k e e' (Cursor t) (Item t)
oneOf = msum . fmap (satisfy . (==))

-- | Matches a single item
single :: (Stream t, Eq (Item t))
       => Item t
       -> IParse k e e' (Cursor t) (Item t)

single = satisfy . (==)

-- | Matches a single item within the inclusive range
range :: (Stream t, Ord (Item t))
      => Item t
      -> Item t
      -> IParse k e e' (Cursor t) (Item t)

range lo hi = satisfy \c -> lo <= c && c <= hi

-- | Matches a decimal digit
digit :: (Stream t, Item t ~ Char)
      => IParse k e e' (Cursor t) (Item t)

digit = range '0' '9'

-- | Matches an uppercase or lowercase ASCII letter
alpha :: (Stream t, Item t ~ Char)
      => IParse k e e' (Cursor t) (Item t)

alpha = range 'A' 'Z' <|> range 'a' 'z'

-- | Matches an ASCII letter or a decimal digit
alnum :: (Stream t, Item t ~ Char)
      => IParse k e e' (Cursor t) (Item t)

alnum = alpha <|> digit
