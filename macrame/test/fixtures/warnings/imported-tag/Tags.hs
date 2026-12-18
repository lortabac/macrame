-- Tags to import, and a macro over a shape.
module Tags (Meta (..), Pair (..), addBoth) where

import Macrame (Expr, Macro, Str)

data Meta = Opt | Key Str

data Pair = Pair Expr Expr

addBoth :: Macro (Pair -> Expr)
macro addBoth (Pair x y) = x + y
