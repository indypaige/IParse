module Text.IParse where

import qualified Data.Bifunctor as Bi
import qualified Data.Text as Text
import Prelude hiding (id, (.))
import Control.Applicative
import Text.IParse.TCont
import Text.IParse.Diag
import Data.Text (Text)
import Control.Category
import Control.Monad
import Control.Arrow
import Data.Either
import Data.String

data IParse k e t a = IParse { runIParse :: t -> TCont k e (a, t) }

instance Diag e => Alternative (IParse k e t) where
  empty   = fail "empty"
  f <|> g = IParse ((<|>) <$> runIParse f <*> runIParse g)

instance Diag e => MonadPlus (IParse k e t) where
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
                                 TCont \h j l ->
                                         runTCont (g t) (\(x, k) ->
                                                           runTCont (f x) (\(y, _) -> h (y, k)) j l) j l

instance Arrow (IParse k e) where
  arr f = IParse \t -> pure (f t, undefined)
  IParse f *** IParse g = IParse \(a, b) ->
                                   TCont \h j k ->
                                           runTCont (f a) (\(a', ka) ->
                                                             runTCont (g b) (\(b', kb) ->
                                                                               h ((a', b'), (ka, kb))) j k) j k

parse :: IParse k e t a -> t -> (a -> k) -> (e -> k) -> (e -> k) -> k
parse p s = runTCont (runIParse p s) . (. fst)

doParse :: IParse (Either e a) e t a -> t -> Either e a
doParse p s = invokeUnsafe (fst <$> runIParse p s)

pfix :: (a -> IParse (Either e (a, t)) e t a) -> IParse k e t a
pfix f = IParse (dfix . flip (runIParse . f . fst . fromRight undefined))

failWith :: e -> IParse k e t a
failWith e = IParse $ const $ throw e

fatalWith :: e -> IParse k e t a
fatalWith e = IParse $ const $ throwFatal e

try :: Diag e => IParse k e t a -> IParse k e t (Maybe a)
try p = (Just <$> p) <|> pure Nothing

notFollowedBy :: Diag e => e -> IParse k e t a -> IParse k e t ()
notFollowedBy e p = try p >>= \case
  Nothing -> pure ()
  Just _  -> failWith e
