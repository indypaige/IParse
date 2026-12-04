module Text.IParse.Span where

data Span = Span
  { lo :: Int
  , hi :: Int
  }
  deriving ( Show
           , Ord
           , Eq
           )

instance Semigroup Span where
  Span lo _ <> Span _ hi = Span lo hi
