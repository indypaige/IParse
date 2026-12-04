module Text.IParse where

import qualified Data.Bifunctor as Bi
import qualified Data.Text as Text
import Prelude hiding (id, (.))
import Control.Applicative
import Text.IParse.QCont
import Text.IParse.Diag
import Data.Text (Text)
import Control.Category
import Control.Monad
import Control.Arrow
import Data.Either
import Data.String

data IParse k e t a = IParse { runIParse :: t -> QCont k e (a, t) }

instance Alternative (IParse k e t) where
  empty   = IParse $ const empty
  f <|> g = IParse ((<|>) <$> runIParse f <*> runIParse g)

instance MonadPlus (IParse k e t) where
  mzero = empty
  mplus = (<|>)

instance Diag e => MonadFail (IParse k e t) where
  fail s = IParse $ const $ throw (fromText (Text.pack s))

instance Applicative (IParse k e t) where
  pure x                = IParse \t -> pure (x, t)

  IParse f <*> IParse g = IParse \t -> do
    (f', t')  <- f t
    (g', t'') <- g t'
    pure (f' g', t'')

instance Functor (IParse k e t) where
  fmap f (IParse g) = IParse \t -> Bi.first f <$> (g t)

instance Monad (IParse k e t) where
  IParse f >>= g = IParse \t -> do
    (a, t') <- f t
    runIParse (g a) t'

instance Category (IParse k e) where
  id                  = IParse \t -> pure (t, t)
  IParse f . IParse g = IParse \t ->
                                 QCont \h i j l ->
                                         runQCont (g t) (\(x, k) ->
                                                           runQCont (f x) (\(y, _) -> h (y, k)) i j l) i j l

instance Arrow (IParse k e) where
  arr f = IParse \t -> pure (f t, t)
  IParse f *** IParse g = IParse \(a, b) ->
                                   QCont \h i j k ->
                                           runQCont (f a) (\(a', ka) ->
                                                             runQCont (g b) (\(b', kb) ->
                                                                               h ((a', b'), (ka, kb))) i j k) i j k

parse :: IParse k e t a -> t -> (a -> k) -> k -> (e -> k) -> (e -> k) -> k
parse p s = runQCont (runIParse p s) . (. fst)

doParse :: IParse (Result e a) e t a -> t -> Result e a
doParse p s = invokeUnsafe (fst <$> runIParse p s)

failWith :: e -> IParse k e t a
failWith e = IParse $ const $ throw e

fatalWith :: e -> IParse k e t a
fatalWith e = IParse $ const $ throwFatal e

try :: Diag e => IParse k e t a -> IParse k e t (Maybe a)
try p = (Just <$> p) <|> pure Nothing

orFatal :: Diag e => IParse k e t a -> e -> IParse k e t a
p `orFatal` e = p <|> fatalWith e

sepBy :: Alternative m => m a -> m sep -> m [a]
sepBy p sep = sepBy1 p sep <|> pure []

sepBy1 :: Alternative m => m a -> m sep -> m [a]
sepBy1 p sep = (:) <$> p <*> many (sep *> p)

sepEndBy :: Alternative f => f a -> f sep -> f [a]
sepEndBy p sep = sepEndBy1 p sep <|> pure []

sepEndBy1 :: Alternative f => f a -> f sep -> f [a]
sepEndBy1 p sep = (:) <$> p <*> many (sep *> p) <* optional sep
