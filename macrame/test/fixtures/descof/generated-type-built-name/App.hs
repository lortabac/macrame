-- The built name Colour names a type that a use here generates.
module App where

import Lib

colors :: [(String, Int)]
colors = expand byName colour

expand colours
