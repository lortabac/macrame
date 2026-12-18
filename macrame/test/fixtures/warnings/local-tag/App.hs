-- A constructor used only as a tag, and no signature names its type.
module App (x) where

import Macrame (Expr, Macro)

data Meta = Opt

plain :: Macro (Expr -> Expr)
macro plain (v :@ Opt) = v
macro plain v = v

x :: Int
x = expand plain (1 :@ Opt)
