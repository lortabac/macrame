{-# LANGUAGE TemplateHaskellQuotes #-}

-- A type macro where an expression is expected: in a body and in an
-- argument.
module TypeMacroAsExpr where

import Macrame

pair :: Macro (Ty -> Ty)

macro pair t = [t| (t, t) |]

double :: Macro (Expr -> Expr)

macro double x = x + x

bad :: Macro Expr

macro bad = Just (expand pair Int)

y = expand double (expand pair Int)
