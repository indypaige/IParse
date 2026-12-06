module Text.IParse.Span where

-- | A span representing a range of positions in the input
--
-- * @lo@ - starting position
-- * @hi@ - ending position
data Span = Span
  { lo :: Int
  , hi :: Int
  }
  deriving ( Show
           , Ord
           , Eq
           )

instance Semigroup Span where
  Span lo hi <> Span lo' hi' = Span (min lo lo') (max hi hi')
