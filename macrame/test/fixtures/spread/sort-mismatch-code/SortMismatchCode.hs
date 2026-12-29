{-# LANGUAGE TemplateHaskellQuotes #-}

-- The list of a spread in code with the wrong sort. The macros in
-- opaque code give the same message as the ones in a term.
module SortMismatchCode where

import Macrame

strsInType :: Macro ([Str] -> Ty)
macro strsInType xs = [t| Either (spread xs) |]

strsInTypeOpaque :: Macro ([Str] -> Ty)
macro strsInTypeOpaque xs = [t| forall a. a -> Either (spread xs) |]

exprsInType :: Macro ([Expr] -> Ty)
macro exprsInType xs = [t| Either (spread xs) |]

exprsInTypeOpaque :: Macro ([Expr] -> Ty)
macro exprsInTypeOpaque xs = [t| forall a. a -> Either (spread xs) |]

tysInExpr :: Macro ([Ty] -> Expr)
macro tysInExpr xs = show (spread xs)

tysInExprOpaque :: Macro ([Ty] -> Expr)
macro tysInExprOpaque xs = \x -> max x (spread xs)

shapesInExpr :: Macro ([Constr] -> Expr)
macro shapesInExpr xs = show (spread xs)

shapesInExprOpaque :: Macro ([Constr] -> Expr)
macro shapesInExprOpaque xs = \x -> max x (spread xs)

shapesInType :: Macro ([Constr] -> Ty)
macro shapesInType xs = [t| Either (spread xs) |]

shapesInTypeOpaque :: Macro ([Constr] -> Ty)
macro shapesInTypeOpaque xs = [t| forall a. a -> Either (spread xs) |]

tys :: Macro [Ty]
macro tys = [Int]

exprs :: Macro [Expr]
macro exprs = [1]

useInExpr :: Macro Expr
macro useInExpr = show (spread (expand tys))

useInType :: Macro Ty
macro useInType = [t| Maybe (spread (expand exprs)) |]

chain :: Macro ([Var] -> Expr)
macro chain vars = max (spread (1 : vars))
