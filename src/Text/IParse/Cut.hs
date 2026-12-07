module Text.IParse.Cut where

import Text.IParse.Internal
import Text.IParse.QCont

-- | Cut a recoverable error producing a fatal error
class Cut e e' where
  -- | Converts a recoverable error into a fatal error
  cut :: e -> e'

instance Cut e e where
  cut = id

-- | Commits to a parsing computation.
-- Promotes recoverable failures into fatal failures
commit :: Cut e e' => IParse k e e' t a -> IParse k e e' t a
commit (IParse p) = IParse \t ->
                             QCont \f g _ j ->
                                     runQCont (p t) f g (j . cut) j
