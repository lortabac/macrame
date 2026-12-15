{-# LANGUAGE TemplateHaskellQuotes #-}

-- A lowercase variable at a Con position, used in an expression and in
-- a type.
module LowercaseCon where

import Macrame

asExpr :: Macro (Con -> Expr)
macro asExpr c = c

e :: Maybe Int
e = expand asExpr Nothing

asType :: Macro (Con -> Ty)
macro asType c = [t| Maybe c |]

t :: expand asType Int
t = Nothing
