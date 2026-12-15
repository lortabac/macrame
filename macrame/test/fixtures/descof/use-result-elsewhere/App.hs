-- The name is written in Lib: it is not looked up, even though this
-- module has its own User.
module App where

import Lib
import Macrame

data User = User

xs :: [(String, Int)]
xs = expand outline (expand descOf (expand userCon))
