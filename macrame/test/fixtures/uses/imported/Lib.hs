{-# LANGUAGE TemplateHaskellQuotes #-}

module Lib (pair, swap, double, upper) where

import Data.Char (toUpper)
import Macrame

pair :: Macro (Ty -> Ty)
macro pair t = [t| (t, t) |]

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

double :: Macro (Expr -> Expr)
macro double x = x * 2

-- toUpper is resolved here: the user doesn't import it.
upper :: Macro (Expr -> Expr)
macro upper c = toUpper c
