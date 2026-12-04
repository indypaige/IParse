module Text.IParse.QCont where

import Control.Applicative

data QCont k e a = QCont { runQCont :: (a -> k) -> k -> (e -> k) -> (e -> k) -> k }

throw :: e -> QCont k e a
throw x = QCont \_ _ g _ -> g x

throwFatal :: e -> QCont k e a
throwFatal x = QCont \_ _ _ g -> g x

instance Alternative (QCont k e) where
  empty   = QCont \_ f _ _ -> f
  f <|> g = QCont \h i j k -> runQCont f h (runQCont g h i j k) (\_ -> runQCont g h i j k) k

instance MonadFail (QCont k e) where
  fail _ = empty

instance Applicative (QCont k e) where
  pure x  = QCont \f _ _ _ -> f x
  f <*> g = QCont \h i j k -> runQCont f (\f' -> runQCont g (\g' -> h (f' g')) i j k) i j k

instance Functor (QCont k e) where
  fmap f (QCont g) = QCont \h i j k -> g (\a -> h (f a)) i j k

instance Monad (QCont k e) where
  f >>= g = QCont \h i j k -> runQCont f (\a -> runQCont (g a) h i j k) i j k

data Result e a
  = Success a
  | Failure e
  | Fatal e
  | Empty
  deriving ( Functor
           , Show
           , Ord
           , Eq
           )

invokeUnsafe :: QCont (Result e a) e a -> Result e a
invokeUnsafe k = runQCont k Success Empty Failure Fatal

wrap :: Either e a -> QCont k e a
wrap = either throw pure
