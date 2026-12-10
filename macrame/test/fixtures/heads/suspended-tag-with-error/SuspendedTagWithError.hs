-- A suspended macro reports nothing; the other macro's error stops
-- the module before GHC sees Feild.
module SuspendedTagWithError where

import Macrame (Expr, Macro, Var)

data Meta = Opt Feild

m :: Macro (Expr -> Expr)
macro m (x :@ Opt) = x

wrong :: Macro (Var -> Expr)
macro wrong [a, b] = 1
