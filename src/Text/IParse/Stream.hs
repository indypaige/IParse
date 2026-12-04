module Text.IParse.Stream where

import qualified Data.List as List
import qualified Data.Text as Text
import Data.Text (Text)

class Stream a where
  type Item a

  uncons :: a -> Maybe (Item a, a)

  taking :: Int -> a -> a

  sizeof :: a -> Int

  length :: Item a -> Int
  length = const 1
  

instance Stream [a] where
  type Item [a] = a

  uncons = List.uncons
  sizeof = List.length
  taking = List.take

instance Stream Text where
  type Item Text = Char

  uncons = Text.uncons
  sizeof = Text.length
  taking = Text.take
