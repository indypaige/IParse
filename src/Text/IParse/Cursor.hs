module Text.IParse.Cursor where

import qualified Text.IParse.Stream as Stream
import Text.IParse.Stream (Stream(..))
import Control.Category (id)
import Prelude hiding (id)
import Control.Applicative
import Text.IParse.QCont
import Data.Text (Text)
import Text.IParse.Diag
import Text.IParse.Span
import Text.IParse

data Cursor t = Cursor
 { cursorPos :: Int
 , cursorRem :: t
 }
 deriving ( Show
          , Ord
          , Eq
          )

getPos :: IParse k e (Cursor t) Int
getPos = cursorPos <$> id

spanned :: forall k e t a. Stream t
        => IParse k e (Cursor t) a
        -> IParse k e (Cursor t) (a, Span)
spanned p = do
  lo <- getPos
  (xs, x) <- match p
  let n = sfoldl (\n x -> n + Stream.length @t x) 0 xs
  pure (x, Span lo (lo + n))

token :: forall t k e. Stream t => IParse k e (Cursor t) (Item t)
token = IParse \(Cursor p t) -> case Stream.uncons t of
                       Nothing      -> empty
                       Just (x, xs) -> pure (x, Cursor (p + Stream.length @t x) xs)

peek :: Stream t => IParse k e (Cursor t) (Maybe (Item t))
peek = IParse \c@(Cursor p t) -> pure (fst <$> uncons t, c)

eof :: (Stream t, Diag e) => IParse k e (Cursor t) ()
eof = do
  (a, span) <- spanned peek

  case a of
    Nothing -> pure ()
    Just i  -> failWith (withSpan "expected end of file" span)

satisfy :: (Diag e, Stream t) => (Item t -> Bool) -> IParse k e (Cursor t) (Item t)
satisfy f = token >>= \i -> if f i then pure i else empty

tchar :: Diag e => Char -> IParse k e (Cursor Text) Char
tchar = satisfy . (==)

match :: Stream t
      => IParse k e (Cursor t) a
      -> IParse k e (Cursor t) (t, a)
match p = IParse \(Cursor pos input) -> do
  (a, Cursor end rest) <- runIParse p (Cursor pos input)
  pure ((Stream.taking (end - pos) input, a), Cursor end rest)

withStream :: a -> IParse k e (Cursor t) (Cursor a)
withStream t = (\c -> c { cursorRem = t }) <$> id

mapCursor :: (Cursor t -> Cursor t) -> IParse k e (Cursor t) ()
mapCursor f = IParse \c -> pure ((), f c)

reset :: IParse k e (Cursor t) ()
reset = mapCursor (\(Cursor p r) -> Cursor 0 r)

anyItemBut :: (Stream t, Diag e)
           => (Item t -> Bool)
           -> IParse k e (Cursor t) (Item t)
anyItemBut f = peek >>= \case
  Just x | f x -> empty
  _            -> token

thenNot :: (Stream t, Diag e)
          => (Item t -> Bool)
          -> IParse k e (Cursor t) a
          -> IParse k e (Cursor t) a
thenNot f p = peek >>= \case
  Just x | f x -> empty
  _            -> p

region :: IParse k e (Cursor t) a
       -> IParse k e (Cursor t) a
region p = do
  pos <- getPos
  a   <- p
  mapCursor \c -> c { cursorPos = pos}
  pure a
