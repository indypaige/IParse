module Text.IParse.Diag where

import Text.IParse.Stream hiding (length)
import Data.Text (Text, pack)
import Control.Applicative
import Text.IParse.Cursor
import Text.IParse.Span
import Control.Monad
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

bounded :: (Stream t, Diag e, Diag e')
        => Int
        -> Int
        -> IParse k e e' (Cursor t) a
        -> IParse k e e' (Cursor t) [a]

bounded lo hi p = do
  (_, s) <- spanned peek

  when (lo > hi) do
    fatalWith (diag "lo is greater than hi" s)

  (r, span) <- spanned $ many p

  let len = length r

  when (len < lo) do
    failWith (diag ("must be at least " <> pack (show lo)) span)

  when (len > hi) do
    failWith (diag ("must be at most " <> pack (show hi)) span)

  pure r
