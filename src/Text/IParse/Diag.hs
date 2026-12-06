module Text.IParse.Diag where

import Text.IParse.Stream hiding (length)
import Data.Text (Text, pack)
import Control.Applicative
import Text.IParse.Cursor
import Text.IParse.Span
import Control.Monad
import Text.IParse

-- | A parsing failure containing an error message and source span
data Failure = Failure Text Span
  deriving Show

-- | Defines how to construct an error value from a message and a source span
class Diag e where
  -- | Constructs a diagnostic from an error message and a source span
  diag :: Text -> Span -> e

instance Diag Failure where
  diag = Failure

instance Diag Text where
  diag x _ = x

-- | Succeeds when the stream is at the end of input
-- Otherwise, raises a recoverable failure
eof :: (Stream t, Diag e) => IParse k e e' (Cursor t) ()
eof = do
  (a, span) <- spanned peek

  case a of
    Nothing -> pure ()
    Just _  -> failWith (diag "expected end of file" span)

-- | Parses a bounded number of occurrences of a parser
--
-- The resulting list must contain at least @lo@ and at
-- most @hi@ successful parses.
--
-- Raises a fatal failure if @lo@ is greater than @hi@.
--
-- Raises a recoverable failure if the resulting list
-- falls outside the specified bounds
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

instance (Stream t, Diag e) => MonadFail (IParse k e e' (Cursor t)) where
  fail s = spanned peek >>= \(_, span) -> failWith (diag (pack s) span)
