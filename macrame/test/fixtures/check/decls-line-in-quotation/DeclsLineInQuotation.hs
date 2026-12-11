{-# LANGUAGE TemplateHaskellQuotes #-}

-- A line of a declaration quotation in ordinary code must give
-- declarations.
module DeclsLineInQuotation where

import Macrame

counter :: Macro (Var -> Decls)
macro counter _name = [d| |]

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

q = [d| expand swap (1, 2) |]

r = [d| expand counter foo |]
