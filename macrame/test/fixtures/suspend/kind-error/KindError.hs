-- Wrong kinds in a signature are the plugin's own error: GHC would
-- report them only after typechecking the declarations around the uses.
module KindError where

import Macrame (Expr, Macro)

twoArguments :: Macro Expr Expr
macro twoArguments = 1

applied :: Macro (Expr Expr)
macro applied = 1

x :: Int
x = expand twoArguments

y :: expand applied
y = 1
