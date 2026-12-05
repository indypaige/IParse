module Text.IParse where

import qualified Data.Bifunctor as Bi
import qualified Data.Text as Text
import Prelude hiding (id, (.))
import Effectful.Error.Static
import Data.Functor.Identity
import Control.Applicative
import Text.IParse.QCont
import Data.Text (Text)
import Control.Category
import Effectful.NonDet
import Control.Monad
import Control.Arrow
import Data.Either
import Data.String
import Effectful

data IParse k e e' t a = IParse { runIParse :: t -> QCont k e e' (a, t) }

type IParsePure' k e t a = IParse (Identity k) e e t a

type IParsePure k e e' t a = IParse (Identity k) e e' t a

type IParseEff' k es e t a = IParse (Eff es (Result e e k)) e e t a

type IParseEff k es e e' t a = IParse (Eff (NonDet : Error e : Error e' : es) k) e e' t a

instance Alternative (IParse k e e' t) where
  empty   = IParse $ const empty
  f <|> g = IParse ((<|>) <$> runIParse f <*> runIParse g)

instance MonadPlus (IParse k e e' t) where
  mzero = empty
  mplus = (<|>)

instance Applicative (IParse k e e' t) where
  pure x                = IParse \t -> pure (x, t)

  IParse f <*> IParse g = IParse \t -> do
    (f', t')  <- f t
    (g', t'') <- g t'
    pure (f' g', t'')

instance Functor (IParse k e e' t) where
  fmap f (IParse g) = IParse \t -> Bi.first f <$> (g t)

instance Monad (IParse k e e' t) where
  IParse f >>= g = IParse \t -> do
    (a, t') <- f t
    runIParse (g a) t'

instance Category (IParse k e x) where
  id                  = IParse \t -> pure (t, t)
  IParse f . IParse g = IParse \t ->
                                 QCont \h i j l ->
                                         runQCont (g t) (\(x, k) ->
                                                           runQCont (f x) (\(y, _) -> h (y, k)) i j l) i j l

instance Arrow (IParse k e x) where
  arr f = IParse \t -> pure (f t, t)
  IParse f *** IParse g = IParse \(a, b) ->
                                   QCont \h i j k ->
                                           runQCont (f a) (\(a', ka) ->
                                                             runQCont (g b) (\(b', kb) ->
                                                                               h ((a', b'), (ka, kb))) i j k) i j k

parse :: IParse k e e' t a
      -> t
      -> (a -> k)
      -> k
      -> (e -> k)
      -> (e' -> k)
      -> k

parse p s = runQCont (runIParse p s) . (. fst)

doParseCont :: Cont e e' f => IParse (f a) e e' t a -> t -> f a
doParseCont p s = pass (fst <$> runIParse p s)

doParse :: Applicative f
        => IParse (f (Result e e' a)) e e' t a
        -> t
        -> f (Result e e' a)

doParse p s = invoke (fst <$> runIParse p s)

liftQCont :: QCont k e e' a -> IParse k e e' t a
liftQCont q = IParse \t -> (, t) <$> q

liftCont :: Cont e e' f => f a -> IParse (f k) e e' t a
liftCont = liftQCont . cont

liftQ :: Cont e e f => f a -> IParse (f k) e e t a
liftQ = liftCont

liftIO :: IO a -> IParse (IO k) IOError IOError t a
liftIO = liftQ @IOError

doParsePure :: IParsePure (Result e e' a) e e' t a
         -> t
         -> Result e e' a

doParsePure = (runIdentity .) . doParse

failWith :: e -> IParse k e e' t a
failWith = IParse . const . throw

fatalWith :: e' -> IParse k e e' t a
fatalWith = IParse . const . throwFatal

manyTill :: Alternative f => f a -> f b -> f [a]
manyTill p p' = f
  where
    f = (p' *> pure []) <|> ((:) <$> p <*> f)

skipMany :: Alternative f => f a -> f ()
skipMany = void . many

skipSome :: Alternative f => f a -> f ()
skipSome = void . some

lookAhead :: IParse k e e' t a -> IParse k e e' t a
lookAhead (IParse p) = IParse $ \t ->
                                  QCont $ \f g h j ->
                                            runQCont (p t) (\(a, _) -> f (a, t)) g h j

sepBy :: Alternative f => f a -> f sep -> f [a]
sepBy p sep = sepBy1 p sep <|> pure []

sepBy1 :: Alternative f => f a -> f sep -> f [a]
sepBy1 p sep = (:) <$> p <*> many (sep *> p)

sepByEnd :: Alternative f => f a -> f sep -> f [a]
sepByEnd p sep = sepBy1 p sep <* optional sep <|> pure []
