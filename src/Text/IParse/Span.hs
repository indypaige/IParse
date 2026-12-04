module Text.IParse.Span where

data Span = Span
  { lo :: Int
  , hi :: Int
  }
  deriving ( Show
           , Ord
           , Eq
           )
