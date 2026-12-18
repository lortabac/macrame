-- Gets (:@) from an import, but fails to typecheck: the warning for
-- the import is lost.
module App (p) where

import Ops

p :: P
p = 1 :@ True
