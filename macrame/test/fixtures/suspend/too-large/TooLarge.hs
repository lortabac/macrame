-- A signature whose synonyms take too many steps to unfold. GHC would
-- accept it, but the plugin stops.
module TooLarge where

import Macrame (Expr, Macro)

type P a = (a, a)

deep :: Macro (P (P (P (P (P (P (P (P (P (P (P (P (P (P (P (P (P (P (P (P (P Expr)))))))))))))))))))))
macro deep = (1, 2)
