-- A clause names an imported type. The error comes though the macro is
-- never used.
module App where

import Lib
import Macrame

user :: Macro DataDesc
macro user = expand descOf User
