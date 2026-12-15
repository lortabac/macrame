-- Expands a macro of Lib2, and never names descOf.
module Lib where

import Lib2
import Macrame

outer :: Macro (Con -> Expr)
macro outer T = expand inner T
