-- A clause names a type descOf cannot describe. The macro is never used.
module ClauseUnsupported where

import Macrame

param :: Macro DataDesc
macro param = expand descOf Param

data Param a = Param a
