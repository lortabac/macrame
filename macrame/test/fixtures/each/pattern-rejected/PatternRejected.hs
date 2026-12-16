{-# LANGUAGE BangPatterns #-}

-- A generator pattern is read like a pattern of a head: one macro per
-- case.
module PatternRejected where

import Macrame

bang :: Macro ([Expr] -> Expr)
macro bang xs = each [ x | !x <- xs ]

wrongSort :: Macro ([Con] -> Expr)
macro wrongSort cs = each [ 1 | [] <- cs ]
