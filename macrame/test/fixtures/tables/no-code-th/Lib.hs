-- No module with TemplateHaskell or QuasiQuotes imports this module,
-- directly or not: under -fno-code it gets no code, and its table is
-- kept in memory.
module Lib (pub) where

import Macrame (Expr, Macro)

helper :: Macro (Expr -> Expr)
macro helper x = x + 1

pub :: Macro (Expr -> Expr)
macro pub x = expand helper x
