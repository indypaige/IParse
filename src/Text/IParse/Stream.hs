module Text.IParse.Stream where

import qualified Data.ByteString as ByteString
import qualified Data.List as List
import qualified Data.Text as Text
import Data.ByteString (ByteString)
import Data.Text (Text)
import Text.IParse.Span
import Data.Bifunctor
import Data.Word

-- | A stream of items that can be consumed incrementally
class Stream a where
  -- | The type of items contained in the stream
  type Item a

  -- | Extracts the next item and the remaining stream
  uncons :: a -> Maybe (Item a, a)

  -- | Takes at most the specified number of units from the stream
  --
  -- The unit must be the same unit used in @length@
  taking :: Int -> a -> a

  -- | Returns the length of an item
  --
  -- Defaults to @1@
  length :: Item a -> Int
  length = const 1

  -- | A strict left fold over the items of a stream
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

instance Stream ByteString where
  type Item ByteString = Word8

  uncons = ByteString.uncons
  taking = ByteString.take
  sfoldl = ByteString.foldl'
