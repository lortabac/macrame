-- descOf passed by name, on a type that does not exist.
module App where

import Lib
import Macrame

colors :: [(String, Int)]
colors = expand applyTo descOf Missing
