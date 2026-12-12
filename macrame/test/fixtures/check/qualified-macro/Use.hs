-- Qualified macro names.
module Use where

import qualified Lib as L

x = expand L.swap (1, 2) 3

y = expand L.nope 1
