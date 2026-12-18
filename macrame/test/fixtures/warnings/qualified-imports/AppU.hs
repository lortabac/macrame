-- Only the unqualified import is used: GHC reports the other.
module AppU (x) where

import qualified Lib as L
import Lib (swap)

x :: (Int, Int)
x = expand swap (1, 2)
