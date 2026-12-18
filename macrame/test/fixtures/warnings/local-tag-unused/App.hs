-- Only Opt is used as a tag: GHC still reports Other.
module App (x) where

import Macrame (Expr, Macro)

data Meta = Opt | Other

plain :: Macro (Expr -> Expr)
macro plain (v :@ Opt) = v
macro plain v = v

x :: Int
x = expand plain (1 :@ Opt)
