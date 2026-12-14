-- Written by hand, as the plugin would, but compiled without it: no
-- table.
module Lib (fake) where

import Macrame (Expr)
import Macrame.Internal.Sorts (Macro (..))

fake :: Macro (Expr -> Expr)
fake = Macro
