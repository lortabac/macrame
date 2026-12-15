-- A description named by a macro, used in another module.
module Lib where

import Macrame

user :: Macro DataDesc
macro user = expand descOf User

data User = User { userName :: String }
