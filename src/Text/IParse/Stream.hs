module Text.IParse.Stream where

import qualified Data.List as List
import qualified Data.Text as Text
import Data.Text (Text)
import Text.IParse.Span

class Stream a where
  type Item a

  uncons :: a -> Maybe (Item a, a)

  taking :: Int -> a -> a

  length :: Item a -> Int
  length = const 1

  sfoldl :: (b -> Item a -> b) -> b -> a -> b

instance Stream [a] where
  type Item [a] = a

  uncons = List.uncons
  taking = List.take
  sfoldl = List.foldl'

instance Stream Text where
  type Item Text = Char

  uncons = Text.uncons
  taking = Text.take
  sfoldl = Text.foldl' 
