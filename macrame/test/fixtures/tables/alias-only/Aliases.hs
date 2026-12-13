-- Compiled with the plugin, but defines no macro: its table is empty.
module Aliases (myswap) where

import Lib (swap)
import Macrame (Expr, Macro)

myswap :: Macro ((Expr, Expr) -> Expr)
myswap = swap
