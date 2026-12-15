-- The built name Colour names nothing here.
module App where

import Lib

data Color = Red | Green

colors :: [(String, Int)]
colors = expand byName colour
