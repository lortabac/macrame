{-# LANGUAGE TemplateHaskellQuotes #-}
-- Uses of polymorphic macros: the variables are fixed first, then
-- the rest is checked against them.
module SortVariableUses where

import Macrame

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

same :: Macro (a -> a)
macro same x = x

counter :: Macro (Var -> Decls)
macro counter name = [d| name = 0 |]

toTy :: Macro (Expr -> Ty)
macro toTy _e = [t| Int |]

applyTo :: Macro (a -> Macro (a -> b) -> b)
macro applyTo x k = expand k x

x1 = expand applyTo [1] swap

x2 = expand applyTo 1 same

x3 = expand applyTo foo counter

x4 = expand same (expand counter foo)

x5 = expand applyTo 1 toTy

toPair :: Macro (Expr -> Expr -> Expr)
macro toPair x _y = x

listy :: Macro ([a] -> Expr)
macro listy _xs = 1

answer :: Macro Expr
macro answer = 42

x6 = expand applyTo 1 toPair

x7 = expand listy (expand answer)

callWith :: Macro (Macro (Expr -> Expr) -> Expr)
macro callWith m = expand m 1

useMacro :: Macro (a -> Macro (a -> Expr) -> Expr)
macro useMacro x k = expand k x

x8 = expand useMacro swap callWith
