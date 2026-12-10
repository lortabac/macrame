module B where

import {-# SOURCE #-} A (C)
import Macrame (Expr, Macro)

m :: Macro (C -> Expr)
macro m _x = 1
