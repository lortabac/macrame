-- The description of Lib, used in another module: User is written in
-- Lib, so it cannot name a type of this module.
module App where

import Lib

xs :: [(String, Int)]
xs = expand outline (expand user)
