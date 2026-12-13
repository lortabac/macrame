{-# LANGUAGE TemplateHaskellQuotes #-}

-- Macros that Use expands.
module Lib
  ( Meta (..),
    Desc (..),
    swap,
    allOf,
    double,
    dup,
    applyTo,
    pairOf,
    check,
    describe,
  )
where

import Macrame (Con, Expr, Macro, Ty)

data Meta = Opt

data Desc = Desc Con Expr

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

allOf :: Macro ([Expr] -> Expr)
macro allOf [] = True
macro allOf (x : xs) = x && expand allOf xs

double :: Macro (Expr -> Expr)
macro double x = x + x

-- Used by Use only through the body of a macro of Use.
dup :: Macro (Expr -> Expr)
macro dup x = (x, x)

-- Used by Use only through the body of a macro of Use.
applyTo :: Macro (Expr -> Macro (Expr -> Expr) -> Expr)
macro applyTo x f = expand f x

pairOf :: Macro (Ty -> Ty)
macro pairOf t = [t| (t, t) |]

check :: Macro (Expr -> Expr)
macro check (_ :@ Opt) = True
macro check _ = False

describe :: Macro (Desc -> Expr)
macro describe (Desc c v) = c v
