{-# LANGUAGE TemplateHaskellQuotes #-}

-- Reads in a qualifier of the loop that repeats the Spread.
module ScopeQualifier where

import Macrame

data P = P Int Int

data Pos = Pos Con [Ty]

equation :: Macro (Var -> Con -> [Ty] -> Decls)
macro equation f C tys = [d|
    each f (C (Spread xs)) | x <- xs = x
  |]
  where xs = freshLocals tys

alternative :: Macro ([Ty] -> Expr)
macro alternative tys = \v -> case v of
  Each P (Spread xs) | x <- xs -> x
  where xs = freshLocals tys

withLet :: Macro (Var -> [Pos] -> Decls)
macro withLet f cons = [d|
    each f (C (Spread xs)) | Pos C tys <- cons, let xs = freshLocals tys, x <- xs = x
  |]

nested :: Macro (Var -> [Ty] -> Decls)
macro nested f tys = [d|
    each f (P (Spread xs)) | y <- each [ x | x <- xs ] = y
  |]
  where xs = freshLocals tys

inElement :: Macro ([Ty] -> Expr)
macro inElement tys = each [ \(P (Spread xs)) -> x | x <- xs ]
  where xs = freshLocals tys

outerLoop :: Macro ([Expr] -> [Ty] -> Expr)
macro outerLoop ns tys = each [ each [ \(P (Spread xs)) -> n | n <- ns ] | x <- xs ]
  where xs = freshLocals tys
