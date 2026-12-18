-- The import of Tags is used only by a tag in the head of a local
-- macro.
module AppHead (w) where

import Macrame (Expr, Macro)
import Tags (Meta (Key))

keyed :: Macro (Expr -> Expr)
macro keyed (v :@ Key _) = v
macro keyed v = v

w :: Int
w = expand keyed 1
