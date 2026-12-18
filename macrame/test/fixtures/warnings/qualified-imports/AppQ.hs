-- Only the qualified import is used: GHC reports the other.
module AppQ (x) where

import qualified Lib as L
import Lib (swap)

x :: (Int, Int)
x = expand L.swap (1, 2)
