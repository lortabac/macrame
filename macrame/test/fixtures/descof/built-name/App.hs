-- The built name Color names a type of this module.
module App where

import Lib

data Color = Red | Green

colors :: [(String, Int)]
colors = expand byName color
