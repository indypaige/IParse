module Text.IParse.Cursor where

import qualified Text.IParse.Stream as Stream
import Text.IParse.Stream (Stream(..))
import Control.Lens hiding (uncons)
import Prelude hiding (id, (.))
import Control.Applicative
import Text.IParse.Span
import Control.Category
import Control.Monad
import Text.IParse

data Cursor t = Cursor
  { _cursorPos :: Int
  , _cursorRem :: t
  }

makeLenses ''Cursor

getPos :: IParse k e e' (Cursor t) Int
getPos = view cursorPos <$> id

match :: Stream t
      => IParse k e e' (Cursor t) a
      -> IParse k e e' (Cursor t) (t, a)
match p = IParse \(Cursor pos input) -> do
  (a, Cursor end rest) <- runIParse p (Cursor pos input)
  pure ((Stream.taking (end - pos) input, a), Cursor end rest)

recognize :: Stream t
          => IParse k e e' (Cursor t) a
          -> IParse k e e' (Cursor t) t

recognize = fmap fst . match

spanned :: forall k e e' t a. Stream t
        => IParse k e e' (Cursor t) a
        -> IParse k e e' (Cursor t) (a, Span)

spanned p = do
  lo <- getPos
  (xs, x) <- match p
  let n = Stream.sfoldl (\n x -> n + Stream.length @t x) 0 xs
  pure (x, Span lo (lo + n))

token :: forall t k e e'. Stream t => IParse k e e' (Cursor t) (Item t)
token = IParse \(Cursor p t) -> case Stream.uncons t of
                       Nothing      -> empty
                       Just (x, xs) -> pure (x, Cursor (p + Stream.length @t x) xs)

peek :: Stream t => IParse k e e' (Cursor t) (Maybe (Item t))
peek = IParse \c@(Cursor p t) -> pure (fst <$> uncons t, c)

satisfy :: Stream t => (Item t -> Bool) -> IParse k e e' (Cursor t) (Item t)
satisfy f = token >>= \i -> if f i then pure i else empty

withStream :: a -> IParse k e e' (Cursor t) (Cursor a)
withStream t = (cursorRem .~ t) <$> id

mapCursor :: (Cursor t -> Cursor t) -> IParse k e e' (Cursor t) ()
mapCursor f = IParse \c -> pure ((), f c)

reset :: IParse k e e' (Cursor t) ()
reset = mapCursor (cursorPos .~ 0)

anyItemBut :: Stream t
           => (Item t -> Bool)
           -> IParse k e e' (Cursor t) (Item t)
anyItemBut f = peek >>= \case
  Just x | f x -> empty
  _            -> token

thenNot :: Stream t
        => (Item t -> Bool)
        -> IParse k e e' (Cursor t) a
        -> IParse k e e' (Cursor t) a
thenNot f p = peek >>= \case
  Just x | f x -> empty
  _            -> p

region :: IParse k e e' (Cursor t) a
       -> IParse k e e' (Cursor t) a
region p = do
  pos <- getPos
  a   <- p
  mapCursor (cursorPos .~ pos)
  pure a

takeWhile :: Stream t
          => (Item t -> Bool)
          -> IParse k e e' (Cursor t) [Item t]

takeWhile f = many (satisfy f)

takeWhile1 :: Stream t
          => (Item t -> Bool)
          -> IParse k e e' (Cursor t) [Item t]
takeWhile1 f = some (satisfy f)

tokens :: (Stream t, Eq (Item t))
       => [Item t]
       -> IParse k e e' (Cursor t) [Item t]

tokens = mapM (satisfy . (==))

oneOf :: (Stream t, Eq (Item t))
      => [Item t]
      -> IParse k e e' (Cursor t) (Item t)
oneOf = msum . fmap (satisfy . (==))

single :: (Stream t, Eq (Item t))
       => Item t
       -> IParse k e e' (Cursor t) (Item t)

single = satisfy . (==)

range :: (Stream t, Ord (Item t))
      => Item t
      -> Item t
      -> IParse k e e' (Cursor t) (Item t)

range lo hi = satisfy \c -> lo <= c && c <= hi

digit :: (Stream t, Item t ~ Char)
      => IParse k e e' (Cursor t) (Item t)

digit = range '0' '9'

alpha :: (Stream t, Item t ~ Char)
      => IParse k e e' (Cursor t) (Item t)

alpha = range 'A' 'Z' <|> range 'a' 'z'

alnum :: (Stream t, Item t ~ Char)
      => IParse k e e' (Cursor t) (Item t)

alnum = alpha <|> digit
