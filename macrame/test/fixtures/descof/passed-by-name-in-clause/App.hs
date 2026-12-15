-- descOf is named only in a clause of Lib, passed by name. This module
-- never names it.
module App where

import Lib

data Color = Red | Green

colors :: [(String, Int)]
colors = expand m Color
