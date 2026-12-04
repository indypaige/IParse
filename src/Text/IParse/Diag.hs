module Text.IParse.Diag where

import Data.Text (Text)

class Diag a where
  fromText :: Text -> a
