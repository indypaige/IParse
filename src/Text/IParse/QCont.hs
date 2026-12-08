module Text.IParse.QCont where

import Effectful.NonDet hiding (Empty)
import Effectful.Error.Static
import Data.Functor.Identity
import Control.Applicative
import Control.Exception
import Control.Monad
import Effectful
import Data.Void

-- | A continuation type containing four continuations:
--
-- * Success
-- * Empty
-- * Recoverable Failure
-- * Fatal Failure
--
-- Where the type parameters represent:
--
-- * @k@ - the final continuation type
-- * @e@ - the recoverable error type
-- * @e'@ - the fatal error type
-- * @a@ - the success value type
newtype QCont k e e' a = QCont { runQCont :: (a -> k)
                                          -> k
                                          -> (e -> k)
                                          -> (e' -> k)
                                          -> k
                               }

-- | A class of types that can be lifted into a continuation of any type
class Cont e e' f => LiftQ e e' f where
  -- | Lift @f a@ into @QCont@ 
  liftQ :: f a -> QCont k e e' a
  -- | Extract a success value
  succQ :: f a -> a
 
-- | A class of types that can be represented by @QCont@
--
-- Provides operations for converting a computation into
-- a continuation and  interpreting a  continuation into
-- the underlying computation
--
-- * @e@ - the recoverable error type
-- * @e'@ - the fatal error type
-- * @f@ - the underlying computation
class Cont e e' f where
  -- | Lifts a computation into the continuation
  cont :: f a -> QCont (f k) e e' a
  -- | Executes a continuation into a computation
  pass :: QCont (f a) e e' a -> f a

-- | Raises a recoverable failure
throw :: e -> QCont k e e' a
throw x = QCont \_ _ g _ -> g x

-- | Raises a fatal failure
--
-- This aborts parsing and cannot be recovered
throwFatal :: e' -> QCont k e e' a
throwFatal x = QCont \_ _ _ g -> g x

instance Alternative (QCont k e e') where
  empty   = QCont \_ f _ _ -> f
  f <|> g = QCont \h i j k -> runQCont f h (runQCont g h i j k) (\_ -> runQCont g h i j k) k

instance MonadFail (QCont k e e') where
  fail _ = empty

instance Applicative (QCont k e e') where
   pure x  = QCont \f _ _ _ -> f x
   f <*> g = QCont \h i j k -> runQCont f (\f' -> runQCont g (\g' -> h (f' g')) i j k) i j k

instance Functor (QCont k e e') where
  fmap f (QCont g) = QCont \h i j k -> g (\a -> h (f a)) i j k

instance Monad (QCont k e e') where
  f >>= g = QCont \h i j k -> runQCont f (\a -> runQCont (g a) h i j k) i j k

-- | The result of a parsing operation
--
-- It mirrors the @QCont@ by introducing four
-- variants equivalent to the continuations
data Result e e' a
  = Success a
  | Fatal e'
  | Fail e
  | Empty
  deriving ( Functor
           , Show
           , Ord
           , Eq
           )

type Result' e a = Result e e a

instance LiftQ e e' (Result e e') where
  liftQ (Success a) = QCont \f _ _ _ -> f a
  liftQ (Fatal x)   = QCont \_ _ _ f -> f x
  liftQ (Fail e)    = QCont \_ _ f _ -> f e
  liftQ Empty       = QCont \_ f _ _ -> f

  succQ (Success a) = a

instance Cont e e' (Result e e') where
  cont   = liftQ
  pass k = runQCont k Success Empty Fail Fatal

data EmptyException = EmptyException deriving Show

instance Exception EmptyException

instance (Exception e, Exception e') => Cont e e' IO where
  cont e = QCont \f g h j ->
                   let m = e <|> throwIO EmptyException
                   in try @EmptyException (try @e (try @e' m)) >>= \case
                     Right (Left recoverable) -> h recoverable
                     Right (Right (Left fatal)) -> j fatal
                     Right (Right (Right result)) -> f result
                     Left EmptyException -> g

  pass k = runQCont k pure empty throwIO throwIO

instance ( Error e' :> es
         , Error e :> es
         , Show e'
         , Show e
         ) => Cont e e' (Eff (NonDet : es)) where

  cont m = QCont \f g h j -> do
    result <- raise $ runNonDet OnEmptyRollback $ catchError @e'
      (catchError @e (m >>= f) (const h)) (const j)

    either (const g) pure result

  pass k = runQCont k pure empty (throwError @e) (throwError @e')

-- | Invokes a continuation where @k@ is @f (Result e e' a)@
--
-- Captures outcomes of an effectful computation as a @Result@
invoke :: Applicative f => QCont (f (Result e e' a)) e e' a -> f (Result e e' a)
invoke k = runQCont k
           (pure . Success)
           (pure Empty)
           (pure . Fail)
           (pure . Fatal)

-- | Fix-point for QCont
qfix :: LiftQ e e' f => (f a -> QCont (f a) e e' a) -> QCont k e e' a
qfix f = let fa = pass (f fa) in liftQ fa
