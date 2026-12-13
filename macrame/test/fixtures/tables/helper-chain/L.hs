-- Its macro expands a macro of H. The import serves only the macro:
-- marking it used is a later task.
module L (pub) where

import H (h)
import Macrame (Expr, Macro)

pub :: Macro (Expr -> Expr)
macro pub x = expand h (expand h x)
