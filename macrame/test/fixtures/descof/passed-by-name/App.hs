-- descOf passed by name.
module App where

import Lib
import Macrame

data Color = Red | Green

colors :: [(String, Int)]
colors = expand applyTo descOf Color
