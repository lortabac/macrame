{-# LANGUAGE CPP #-}

-- A clause that CPP rewrites, after lines CPP drops.
module Lib (dup) where

import Macrame (Expr, Macro)

#define TWICE(x) (x, x)
#if 0
nothing :: Int
nothing = 0
#endif

dup :: Macro (Expr -> Expr)
macro dup x = TWICE(x)
