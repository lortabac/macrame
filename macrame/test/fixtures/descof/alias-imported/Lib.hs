-- A value defined as descOf.
module Lib where

import Macrame

alias :: Macro (Con -> DataDesc)
alias = descOf
