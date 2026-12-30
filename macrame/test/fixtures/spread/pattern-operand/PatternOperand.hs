{-# LANGUAGE ViewPatterns #-}

-- The operand of Spread in a pattern must be a bare word: one macro per
-- case.
module PatternOperand where

import Macrame

wildcard :: Macro (Expr -> Expr)
macro wildcard v = case v of C (Spread _) -> 1

qualifiedVariable :: Macro (Expr -> Expr)
macro qualifiedVariable v = case v of C (Spread M.xs) -> 1

qualifiedConstructor :: Macro (Expr -> Expr)
macro qualifiedConstructor v = case v of C (Spread M.Xs) -> 1

tuple :: Macro (Expr -> Expr)
macro tuple v = case v of C (Spread (a, b)) -> 1

bang :: Macro (Expr -> Expr)
macro bang v = case v of C (Spread !x) -> 1

lazy :: Macro (Expr -> Expr)
macro lazy v = case v of C (Spread ~x) -> 1

asPattern :: Macro (Expr -> Expr)
macro asPattern v = case v of C (Spread x@y) -> 1

signature :: Macro (Expr -> Expr)
macro signature v = case v of C (Spread (x :: Int)) -> 1

viewPattern :: Macro (Expr -> Expr)
macro viewPattern v = case v of C (Spread (f -> x)) -> 1

number :: Macro (Expr -> Expr)
macro number v = case v of C (Spread 1) -> 1

string :: Macro (Expr -> Expr)
macro string v = case v of C (Spread "s") -> 1

unit :: Macro (Expr -> Expr)
macro unit v = case v of C (Spread ()) -> 1

emptyList :: Macro (Expr -> Expr)
macro emptyList v = case v of C (Spread []) -> 1

recordForm :: Macro (Expr -> Expr)
macro recordForm v = case v of C (Spread D{}) -> 1

operator :: Macro (Expr -> Expr)
macro operator v = case v of C (Spread (+)) -> 1

spreadAgain :: Macro (Expr -> Expr)
macro spreadAgain v = case v of C (Spread (Spread xs)) -> 1
