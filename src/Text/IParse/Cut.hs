module Text.IParse.Cut where

import Text.IParse.QCont
import Text.IParse

class Cut e e' where
  cut :: e -> e'

instance Cut e e where
  cut = id

commit :: Cut e e' => IParse k e e' t a -> IParse k e e' t a
commit (IParse p) = IParse \t ->
                             QCont \f g _ j ->
                                     runQCont (p t) f g (j . cut) j
