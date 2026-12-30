{-# LANGUAGE TypeAbstractions #-}

-- Spread in a pattern, not applied to one argument: a reserved name. One
-- macro per case.
module PatternReserved where

import Macrame

noArgument :: Macro (Expr -> Expr)
macro noArgument v = case v of C Spread -> 1

twoArguments :: Macro (Expr -> Expr)
macro twoArguments v = case v of C (Spread a b) -> 1

typeArgument :: Macro (Expr -> Expr)
macro typeArgument v = case v of C (Spread @t xs) -> 1

backticks :: Macro (Expr -> Expr)
macro backticks v = case v of a `Spread` b -> 1

recordForm :: Macro (Expr -> Expr)
macro recordForm v = case v of Spread {} -> 1

generatorAlone :: Macro ([Expr] -> Expr)
macro generatorAlone vs = each [ 1 | Spread <- vs ]

generatorTwo :: Macro ([Expr] -> Expr)
macro generatorTwo vs = each [ 1 | Spread a b <- vs ]

generatorTag :: Macro ([Expr] -> Expr)
macro generatorTag vs = each [ x | x :@ Spread <- vs ]
