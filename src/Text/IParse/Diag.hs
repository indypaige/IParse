module Text.IParse.Diag where

import Data.Text (Text, unpack)
import Text.IParse.Span

class Diag a where
  withSpan :: Text -> Span -> a
  withSpan = const . fromText

  fromText :: Text -> a

instance Diag String where
  fromText = unpack

instance Diag Text where
  fromText = id

data Failure
  = Located Text Span
  | Message Text
  deriving Show

instance Diag Failure where
  withSpan = Located
  fromText = Message
