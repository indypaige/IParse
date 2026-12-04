module Text.IParse.DCont where

import Control.Applicative

data DCont k e a = DCont { runDCont :: (a -> k) -> (e -> k) -> k }

throw :: e -> DCont k e a
throw x = DCont \_ g -> g x

instance Alternative (DCont k e) where
  empty   = throw undefined
  f <|> g = DCont \h j -> runDCont f h (\_ -> runDCont g h j)

instance MonadFail (DCont k e) where
  fail _ = empty

instance Applicative (DCont k e) where
  pure x  = DCont \f _ -> f x
  f <*> g = DCont \h j -> runDCont g (\g' -> runDCont f (\f' -> h (f' g')) j) j

instance Functor (DCont k e) where
  fmap f (DCont g) = DCont \h -> g (\a -> h (f a))

instance Monad (DCont k e) where
  f >>= g = DCont \h j -> runDCont f (\a -> runDCont (g a) h j) j

invokeUnsafe :: DCont (Either e a) e a -> Either e a
invokeUnsafe k = runDCont k Right Left

wrap :: Either e a -> DCont k e a
wrap = either throw pure

dfix :: (Either e a -> DCont (Either e a) e a) -> DCont k e a
dfix f = let ea = runDCont (f ea) Right Left in wrap ea
