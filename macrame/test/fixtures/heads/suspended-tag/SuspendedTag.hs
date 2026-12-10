-- A tag whose type GHC rejects: the macro is suspended, and only
-- GHC reports.
module SuspendedTag where

import Macrame (Expr, Macro)

data Meta = Opt Feild

m :: Macro (Expr -> Expr)
macro m (x :@ Opt) = x
