-- A clause names a type imported from two modules. The macro is never
-- used.
module App where

import Lib1
import Lib2
import Macrame

user :: Macro DataDesc
macro user = expand descOf User
