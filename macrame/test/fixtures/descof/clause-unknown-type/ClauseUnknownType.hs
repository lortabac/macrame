-- A clause names a type not in scope. The macro is never used.
module ClauseUnknownType where

import Macrame

user :: Macro DataDesc
macro user = expand descOf Usr

data User = User
