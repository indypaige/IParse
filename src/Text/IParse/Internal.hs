module Text.IParse.Internal where

import qualified Data.Bifunctor as Bi
import qualified Data.Text as Text
import Effectful.NonDet (NonDet)
import Prelude hiding (id, (.))
import Effectful.Error.Static
import Data.Functor.Identity
import Control.Applicative
import Text.IParse.QCont
import Data.Text (Text)
import Control.Category
import Control.Monad
import Control.Arrow
import Data.Either
import Data.String
import Data.Maybe
import Effectful

-- | A parser that consumes input of type @t@ and produces a value of type @a@
--
-- Parsing is represented using @QCont@, providing the four possible outcomes:
--
-- * Success
-- * Empty
-- * Recoverable failure
-- * Fatal failure
--
-- And it's type parameters represent:
--
-- * @k@ - the final continuation type
-- * @e@ - the recoverable error type
-- * @e'@ - the fatal error type
-- * @t@ - the input type
-- * @a@ - the successful result type
newtype IParse k e e' t a = IParse { runIParse :: t -> QCont k e e' (a, t) }

-- | A parser with a unified error type
type IParse' k e t a = IParse k e e t a

-- | A pure parser with a unified error type
type IParsePure' k e t a = IParse (Identity k) e e t a

-- | A pure parser with distinct recoverable and fatal error types
type IParsePure k e e' t a = IParse (Identity k) e e' t a

-- | An effectful parser with a unified error type
--
-- When using this parser, @Result@ owns control flow
type IParseEff' k es e t a = IParse (Eff es (Result e e k)) e e t a

-- | An effectful parser with distinct recoverable and fatal errors
--
-- When using this parser, the effects own control flow using:
--
-- * @NonDet@
-- * @Error e@
-- * @Error e'@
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

instance ArrowApply (IParse k e x) where
  app = IParse \(p, b) -> (\(c, b') -> (c, (p, b'))) <$> runIParse p b

instance ArrowZero (IParse k e x) where
  zeroArrow = empty

instance ArrowChoice (IParse k e e') where
  left (IParse p) = IParse \case
    Right d -> QCont \f _ _ _ -> f (Right d, Right d)
    Left  b -> QCont \f g h j -> runQCont
                                 (p b)
                                 (\(c, b') -> f (Left c, Left b'))
                                 g h j

instance ArrowPlus (IParse k e e') where
  l <+> r = l <|> r

-- | Runs a parser using four continuations for its possible outcomes
--
-- The continuations handle success, empty failure, recoverable failure, and fatal failure, respectively
parse :: IParse k e e' t a
      -> t
      -> (a -> k)

      -> k
      -> (e -> k)
      -> (e' -> k)
      -> k

parse p s = runQCont (runIParse p s) . (. fst)

-- | Runs a parser using the underlying computation's interpreter
doParseCont :: Cont e e' f => IParse (f a) e e' t a -> t -> f a
doParseCont p s = pass (fst <$> runIParse p s)

-- | Runs a parser and capture its outcomes as a @Result@
doParse :: Applicative f
        => IParse (f (Result e e' a)) e e' t a
        -> t
        -> f (Result e e' a)

doParse p s = invoke (fst <$> runIParse p s)

-- | Run a pure parser
doParsePure :: IParsePure (Result e e' a) e e' t a
         -> t
         -> Result e e' a

doParsePure = (runIdentity .) . doParse

-- | Lifts a continuation into a parser without modifying the input
liftQCont :: QCont k e e' a -> IParse k e e' t a
liftQCont q = IParse \t -> (, t) <$> q

-- | Lifts a monad of a result into the continuation
liftK :: Monad m => m (Result e e' a) -> IParse (m (Result e e' k)) e e' t a
liftK m = liftQCont $ QCont \h i j k -> m >>= \case
  Success k' -> h k'
  Fatal   e  -> k e
  Fail    e  -> j e
  Empty      -> i

-- | Lifts a computation into a parser
liftCont :: Cont e e' f => f a -> IParse (f k) e e' t a
liftCont = liftQCont . cont

-- | Lifts a computation with a unified error type
liftCont' :: Cont e e f => f a -> IParse (f k) e e t a
liftCont' = liftCont

-- | Lifts an IO action into a parser
--
-- IO exceptions are used as both the recoverable and fatal error types.
-- With the @IO@ instance of @Cont@, @IOError@ is classified as a fatal
-- failure.
liftIO :: IO a -> IParse (IO k) IOError IOError t a
liftIO = liftCont'

-- | Raises a recoverable parser failure
failWith :: e -> IParse k e e' t a
failWith = IParse . const . throw

-- | Raises a fatal parser failure
fatalWith :: e' -> IParse k e e' t a
fatalWith = IParse . const . throwFatal

-- | Returns a parser until a terminating parser succeeds
manyTill :: Alternative f => f a -> f b -> f [a]
manyTill p p' = f
  where
    f = (p' *> pure []) <|> ((:) <$> p <*> f)

-- | Repeats a parser zero or more times, discarding its results
skipMany :: Alternative f => f a -> f ()
skipMany = void . many

-- | Repeats a parser one or more times, discarding its results
skipSome :: Alternative f => f a -> f ()
skipSome = void . some

-- | Runs a parser without consuming its input
lookAhead :: IParse k e e' t a -> IParse k e e' t a
lookAhead (IParse p) = IParse $ \t ->
                                  QCont $ \f g h j ->
                                            runQCont (p t) (\(a, _) -> f (a, t)) g h j

-- | Parses zero or more occurrences of @p@ seperated by @sep@
sepBy :: Alternative f => f a -> f sep -> f [a]
sepBy p sep = sepBy1 p sep <|> pure []

-- | Parses one or more occurrences of @p@ seperated by @sep@
sepBy1 :: Alternative f => f a -> f sep -> f [a]
sepBy1 p sep = (:) <$> p <*> many (sep *> p)

-- | Parses one or more occurrences of @p@ seperated by @sep@
-- with a possible trailing @sep@
sepByEnd :: Alternative f => f a -> f sep -> f [a]
sepByEnd p sep = sepBy1 p sep <* optional sep <|> pure []

-- | Fix-point combinator for IParse
pfix :: forall e e' f k a t. LiftQ e e' f
     => (a -> IParse (f (a, t)) e e' t a)
     -> IParse k e e' t a

pfix f = IParse (qfix . flip (runIParse . f . fst . succQ @e @e'))

-- | ArrowLoop analogue
ploop :: forall e e' f k b c d. LiftQ e e' f
      => IParse (f ((c, d), (b, d))) e e' (b, d) (c, d)
      -> IParse k e e' b c

ploop (IParse p) = IParse \b -> f <$> qfix @e @e' @f \fa ->
                                                       p (b, snd (fst (succQ @e @e' fa)))
  where
    f ((c, _), (b, _)) = (c, b)

-- | Lift a @Maybe@ into the @f@
liftMaybe :: Alternative f => Maybe a -> f a
liftMaybe = maybe empty pure
