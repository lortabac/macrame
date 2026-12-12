{-# LANGUAGE TemplateHaskell #-}

-- Declarations where an expression is needed, and the other way
-- around.
module DeclsInExpression where

import Macrame

counter :: Macro (Var -> Decls)
macro counter _name = [d| |]

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

x = expand counter foo

$(expand counter foo)

expand swap (1, 2)

expand counter 1
