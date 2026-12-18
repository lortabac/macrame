-- A loop loaded from another module.
module App where

import Lib (enum)

expand enum Size [Small, Large]

small :: String
small = describe Small
