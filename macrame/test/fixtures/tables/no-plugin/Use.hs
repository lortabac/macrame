-- Lib is compiled without the plugin, so it has no table.
module Use (x) where

import Lib (fake)

x :: Int
x = expand fake 1
