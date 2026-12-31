{-# LANGUAGE TemplateHaskellQuotes #-}

-- A fresh name as an argument at a sort variable.
module NameSortVariables where

import Macrame

data P = P Int Int

idm :: Macro (a -> Expr)
macro idm _a = 1

two :: Macro (a -> a -> Expr)
macro two _a _b = 1

listy :: Macro ([a] -> Expr)
macro listy _as = 1

pairy :: Macro ((a, a) -> Expr)
macro pairy _p = 1

applyTo :: Macro (a -> Macro (a -> b) -> b)
macro applyTo v f = expand f v

named :: Macro (Var -> Expr)
macro named v = v

typed :: Macro (Ty -> Expr)
macro typed t = (1 :: t)

alone :: Macro ([Ty] -> Expr)
macro alone tys = \(P (Spread xs)) ->
  each [ expand idm x | x <- xs ]
  where xs = freshLocals tys

bothLocal :: Macro ([Ty] -> Expr)
macro bothLocal tys = \(P (Spread xs)) ->
  each [ expand two x y | x <- xs, y <- xs ]
  where xs = freshLocals tys

withLiteral :: Macro ([Ty] -> Expr)
macro withLiteral tys = \(P (Spread xs)) ->
  each [ expand two x 0 | x <- xs ]
  where xs = freshLocals tys

inList :: Macro ([Ty] -> Expr)
macro inList tys = \(P (Spread xs)) ->
  each [ expand listy [x] | x <- xs ]
  where xs = freshLocals tys

loopAtList :: Macro ([Ty] -> Expr)
macro loopAtList tys = \(P (Spread xs)) ->
  expand listy (each [ x | x <- xs ])
  where xs = freshLocals tys

varFirst :: Macro (Var -> [Ty] -> Expr)
macro varFirst v tys = \(P (Spread xs)) ->
  each [ expand two v x | x <- xs ]
  where xs = freshLocals tys

varLast :: Macro (Var -> [Ty] -> Expr)
macro varLast v tys = \(P (Spread xs)) ->
  each [ expand two x v | x <- xs ]
  where xs = freshLocals tys

applyNamed :: Macro ([Ty] -> Expr)
macro applyNamed tys = \(P (Spread xs)) ->
  each [ expand applyTo x named | x <- xs ]
  where xs = freshLocals tys

applyTyped :: Macro ([Ty] -> Expr)
macro applyTyped tys = \(P (Spread xs)) ->
  each [ expand applyTo x typed | x <- xs ]
  where xs = freshLocals tys

atList :: Macro ([Ty] -> Expr)
macro atList tys = \(P (Spread xs)) ->
  each [ expand listy x | x <- xs ]
  where xs = freshLocals tys

atPair :: Macro ([Ty] -> Expr)
macro atPair tys = \(P (Spread xs)) ->
  each [ expand pairy x | x <- xs ]
  where xs = freshLocals tys

tyFirst :: Macro (Ty -> [Ty] -> Expr)
macro tyFirst t tys = \(P (Spread xs)) ->
  each [ expand two t x | x <- xs ]
  where xs = freshLocals tys

strLast :: Macro (Str -> [Ty] -> Expr)
macro strLast s tys = \(P (Spread xs)) ->
  each [ expand two x s | x <- xs ]
  where xs = freshLocals tys

wholeListVar :: Macro ([Ty] -> Expr)
macro wholeListVar tys = \(P (Spread xs)) ->
  each [ expand idm xs | x <- xs ]
  where xs = freshLocals tys

mixVarList :: Macro (Var -> [Ty] -> Expr)
macro mixVarList v tys = \(P (Spread xs)) ->
  each [ expand listy [v, x] | x <- xs ]
  where xs = freshLocals tys
