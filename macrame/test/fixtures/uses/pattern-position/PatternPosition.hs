-- A use in the place of a pattern: GHC's parser rejects it.
module PatternPosition where

import Macrame

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

g :: (Int, Int) -> Int
g (expand swap (a, b)) = a
