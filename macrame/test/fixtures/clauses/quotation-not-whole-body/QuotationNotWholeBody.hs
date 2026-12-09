{-# LANGUAGE TemplateHaskellQuotes #-}

module QuotationNotWholeBody where

import Macrame (Decls, Expr, Macro, Ty)

e1 :: Macro (Expr -> Expr)
e2 :: Macro (Expr -> Expr)
e3 :: Macro (Expr -> Expr)
e4 :: Macro (Expr -> Expr)
d1 :: Macro Decls
t1 :: Macro Ty
d2 :: Macro Decls
w1 :: Macro Expr
n1 :: Macro Expr

macro e1 x = [| x |]
macro e2 x = [e| x |]
macro e3 x = [p| x |]
macro e4 x = [|| x ||]
macro d1 = id [d| |]
macro t1 = ([t| Int |])
macro d2 = [d|
  y :: Int
  y = length [| 1 |]
  |]
macro w1 = v
  where
    v = [| 1 |]
macro n1 = ''Int
