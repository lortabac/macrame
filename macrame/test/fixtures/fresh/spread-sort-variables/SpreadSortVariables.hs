{-# LANGUAGE TemplateHaskellQuotes #-}

-- A spread of a fresh list at a sort variable. The list fixes nothing.
module SpreadSortVariables where

import Macrame

data P = P Int Int

idm :: Macro (a -> Expr)
macro idm _a = 1

listy :: Macro ([a] -> Expr)
macro listy _as = 1

lists :: Macro ([a] -> [a] -> Expr)
macro lists _as _bs = 1

nested :: Macro ([[a]] -> Expr)
macro nested _ass = 1

applyTo :: Macro (a -> Macro (a -> b) -> b)
macro applyTo v f = expand f v

count :: Macro ([Expr] -> Expr)
macro count es = each [ show e | e <- es ]

vars :: Macro ([Var] -> Expr)
macro vars vs = [spread vs]

-- Accepted.
exprFirst :: Macro ([Expr] -> [Ty] -> Expr)
macro exprFirst es tys = \(P (Spread xs)) -> expand listy [spread es, spread xs]
  where xs = freshLocals tys

exprLast :: Macro ([Expr] -> [Ty] -> Expr)
macro exprLast es tys = \(P (Spread xs)) -> expand listy [spread xs, spread es]
  where xs = freshLocals tys

exprElement :: Macro (Expr -> [Ty] -> Expr)
macro exprElement e tys = \(P (Spread xs)) -> expand listy [spread xs, e]
  where xs = freshLocals tys

byMacro :: Macro ([Ty] -> Expr)
macro byMacro tys = \(P (Spread xs)) -> expand applyTo [spread xs] count
  where xs = freshLocals tys

-- Nothing fixes the variable.
alone :: Macro ([Ty] -> Expr)
macro alone tys = \(P (Spread xs)) -> expand listy [spread xs]
  where xs = freshLocals tys

withLiteral :: Macro ([Ty] -> Expr)
macro withLiteral tys = \(P (Spread xs)) -> expand listy [1, spread xs]
  where xs = freshLocals tys

withName :: Macro ([Ty] -> Expr)
macro withName tys = \(P (Spread xs)) -> each [ expand listy [x, spread xs] | x <- xs ]
  where xs = freshLocals tys

twoLists :: Macro ([Ty] -> Expr)
macro twoLists tys = \(P (Spread xs)) (P (Spread ys)) -> expand lists [spread xs] [spread ys]
  where
    xs = freshLocals tys
    ys = freshLocals tys

wholeArgument :: Macro ([Ty] -> Expr)
macro wholeArgument tys = \(P (Spread xs)) -> expand idm [spread xs]
  where xs = freshLocals tys

-- A list inside a structure at a bare variable: not looked at.
inTuple :: Macro ([Ty] -> Expr)
macro inTuple tys = \(P (Spread xs)) -> expand idm (xs, 1)
  where xs = freshLocals tys

tupleInList :: Macro ([Ty] -> Expr)
macro tupleInList tys = \(P (Spread xs)) -> expand listy [(xs, 1)]
  where xs = freshLocals tys

listInList :: Macro ([Ty] -> Expr)
macro listInList tys = \(P (Spread xs)) -> expand idm [xs]
  where xs = freshLocals tys

tupleFixed :: Macro ((Expr, Expr) -> [Ty] -> Expr)
macro tupleFixed p tys = \(P (Spread xs)) -> expand listy [p, (xs, 1)]
  where xs = freshLocals tys

-- Fixed as another sort.
varFirst :: Macro ([Var] -> [Ty] -> Expr)
macro varFirst vs tys = \(P (Spread xs)) -> expand listy [spread vs, spread xs]
  where xs = freshLocals tys

varLast :: Macro ([Var] -> [Ty] -> Expr)
macro varLast vs tys = \(P (Spread xs)) -> expand listy [spread xs, spread vs]
  where xs = freshLocals tys

tyFirst :: Macro ([Ty] -> Expr)
macro tyFirst tys = \(P (Spread xs)) -> expand listy [spread tys, spread xs]
  where xs = freshLocals tys

varsMacro :: Macro ([Ty] -> Expr)
macro varsMacro tys = \(P (Spread xs)) -> expand applyTo [spread xs] vars
  where xs = freshLocals tys

atNested :: Macro ([Ty] -> Expr)
macro atNested tys = \(P (Spread xs)) -> expand nested [spread xs]
  where xs = freshLocals tys
