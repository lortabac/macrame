{-# LANGUAGE TemplateHaskellQuotes #-}

module Lib where

import Macrame

equalEqs :: Macro (Var -> [Constr] -> Decls)
macro equalEqs _ [] = [d| |]
macro equalEqs f (PosCon C tys : cs) = [d|
    f (C (Spread xs)) (C (Spread ys)) =
      expand allEqual [spread xs] [spread ys]
    expand equalEqs f cs
  |]
  where
    xs = freshLocals tys
    ys = freshLocals tys

allEqual :: Macro ([Expr] -> [Expr] -> Expr)
macro allEqual [] []             = True
macro allEqual (x : xs) (y : ys) = x == y && expand allEqual xs ys
