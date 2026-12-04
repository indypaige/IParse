module Text.IParse.TCont where

import Control.Applicative

data TCont k e a = TCont { runTCont :: (a -> k) -> (e -> k) -> (e -> k) -> k }

throw :: e -> TCont k e a
throw x = TCont \_ g _ -> g x

throwFatal :: e -> TCont k e a
throwFatal x = TCont \_ _ g -> g x

instance Alternative (TCont k e) where
  empty   = throw undefined
  f <|> g = TCont \h j k -> runTCont f h (\_ -> runTCont g h j k) k

instance MonadFail (TCont k e) where
  fail _ = empty

instance Applicative (TCont k e) where
  pure x  = TCont \f _ _ -> f x
  f <*> g = TCont \h j k -> runTCont f (\f' -> runTCont g (\g' -> h (f' g')) j k) j k

instance Functor (TCont k e) where
  fmap f (TCont g) = TCont \h j k -> g (\a -> h (f a)) j k

instance Monad (TCont k e) where
  f >>= g = TCont \h j k -> runTCont f (\a -> runTCont (g a) h j k) j k

invokeUnsafe :: TCont (Either e a) e a -> Either e a
invokeUnsafe k = runTCont k Right Left Left

wrap :: Either e a -> TCont k e a
wrap = either throw pure

dfix :: (Either e a -> TCont (Either e a) e a) -> TCont k e a
dfix f = let ea = runTCont (f ea) Right Left Left in wrap ea
