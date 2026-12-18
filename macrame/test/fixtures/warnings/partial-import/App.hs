-- Only swap and Opt are used: GHC reports other, and the import of
-- Key. Key has an import of its own: GHC 9.12.2 and 9.12.4 report a
-- constructor in a list at different columns.
module App (x, y) where

import Lib (other, swap)
import Macrame (Expr, Macro)
import Tags (Meta (Opt))
import Tags (Meta (Key))

tagged :: Macro (Expr -> Expr)
macro tagged (v :@ Opt) = v
macro tagged v = v

x :: (Int, Int)
x = expand swap (1, 2)

y :: Int
y = expand tagged 1
