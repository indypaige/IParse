module Text.IParse.Diag where

import Text.IParse.Stream
import Text.IParse.Cursor
import Data.Text (Text)
import Text.IParse.Span
import Text.IParse

data Failure = Failure Text Span
  deriving Show

class Diag e where
  diag :: Text -> Span -> e

instance Diag Failure where
  diag = Failure

instance Diag Text where
  diag x _ = x

eof :: (Stream t, Diag e) => IParse k e e' (Cursor t) ()
eof = do
  (a, span) <- spanned peek

  case a of
    Nothing -> pure ()
    Just _  -> failWith (diag "expected end of file" span)
