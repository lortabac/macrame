{-# LANGUAGE TemplateHaskellQuotes #-}

-- The list of a spread with the wrong sort, in a list read against a
-- list sort: one macro per case.
module ListSortMismatch where

import Macrame

takeExprs :: Macro ([Expr] -> Expr)
macro takeExprs xs = [spread xs]

takeTys :: Macro ([Ty] -> Ty)
macro takeTys ts = [t| Either (spread ts) |]

takeCons :: Macro ([Con] -> Expr)
macro takeCons cs = [spread cs]

answer :: Macro Expr
macro answer = 42

manyTys :: Macro [Ty]
macro manyTys = [Int]

manyExprs :: Macro [Expr]
macro manyExprs = [1]

strsAtTy :: Macro ([Str] -> Ty)
macro strsAtTy strs = expand takeTys [spread strs]

exprsAtTy :: Macro ([Expr] -> Ty)
macro exprsAtTy es = [t| Maybe (expand takeTys [Int, spread es]) |]

tysAtExpr :: Macro ([Ty] -> Expr)
macro tysAtExpr tys = expand takeExprs [spread tys]

varsAtCon :: Macro ([Var] -> Expr)
macro varsAtCon vars = expand takeCons [spread vars]

-- The tail of a chain that is not under a spread is exact.
bareTail :: Macro (Expr -> [Var] -> Expr)
macro bareTail a vars = expand takeExprs (a : vars)

-- A chain under a spread is read by its tail.
literalHead :: Macro ([Var] -> Expr)
macro literalHead vars = expand takeExprs [spread (1 : vars)]

variableHead :: Macro (Expr -> [Var] -> Expr)
macro variableHead e vars = expand takeExprs [spread (e : vars)]

useHead :: Macro ([Var] -> Expr)
macro useHead vars = expand takeExprs [spread (expand answer : vars)]

wrongTail :: Macro ([Ty] -> Expr)
macro wrongTail tys = expand takeExprs [spread (1 : tys)]

-- The same as wrongTail, in code.
wrongTailInCode :: Macro ([Ty] -> Expr)
macro wrongTailInCode tys = id (spread (1 : tys))

useAtExpr :: Macro Expr
macro useAtExpr = expand takeExprs [spread (expand manyTys)]

useAtTy :: Macro Ty
macro useAtTy = expand takeTys [spread (expand manyExprs)]

localBinder :: Macro Expr
macro localBinder = \o -> expand takeExprs [spread o]

literal :: Macro Expr
macro literal = expand takeExprs [spread 1]

generator :: Macro ([Ty] -> Expr)
macro generator tys = each [ y | y <- [spread tys] ]
