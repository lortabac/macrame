-- A tag in a use whose shape has a misspelled field type: the use is
-- replaced, and only GHC reports.
module HeldTagInUse where

import Macrame

data Meta = Opt Feild

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

z :: (Int, Int)
z = expand swap (1 :@ Opt, 2)

z2 :: (Int, Int)
z2 = expand swap (1 :@ Opt, macro)   -- an error inside goes with the use

ok :: (Int, Int)
ok = expand swap (1, 2)
