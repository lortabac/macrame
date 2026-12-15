-- The wrapper of Lib, on a type of this module.
module App where

import Lib

data User = User { userName :: String, userAge :: Int }

expand jsonFor User
