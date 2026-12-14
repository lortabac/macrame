-- An exported macro whose body expands an unexported one, and an
-- unexported tag. Under -Werror: none of them is reported unused.
module Lib (pub, tagged, outer) where

import Macrame (Expr, Macro)

helper :: Macro (Expr -> Expr)
macro helper x = x + 1

pub :: Macro (Expr -> Expr)
macro pub x = expand helper (expand helper x)

data Meta = Opt

tagged :: Macro (Expr -> Expr)
macro tagged (_ :@ Opt) = True
macro tagged _ = False

outer :: Macro Expr
macro outer = expand tagged (() :@ Opt)
