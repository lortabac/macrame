{-# LANGUAGE ParallelListComp #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- A qualifier is a generator or a let: one macro per case.
module BadQualifier where

import Macrame

guard :: Macro ([Expr] -> Expr)
macro guard xs = each [ x | x <- xs, x > 0 ]

parallel :: Macro ([Expr] -> [Expr] -> Expr)
macro parallel xs ys = each [ (x, y) | x <- xs | y <- ys ]

equationGuard :: Macro ([Con] -> Decls)
macro equationGuard cs = [d|
    each f C | C <- cs, True = 1
  |]
