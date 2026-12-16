{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Each must be the whole pattern of a case alternative: one macro per
-- case.
module NotOutermost where

import Macrame

consOfEach :: Macro ([Expr] -> Expr)
macro consOfEach xs = \case
  Each a : as | _x <- xs -> (a, as)

cases :: Macro ([Con] -> Expr)
macro cases cs = \cases
  (Each C) y | C <- cs -> y

generator :: Macro ([Expr] -> Expr)
macro generator xs = each [ x | Each x <- xs ]

loopLet :: Macro ([Var] -> Expr)
macro loopLet vs = each [ 1 | v <- vs, let Each w = v ]

argument :: Macro Decls
macro argument = [d|
    f (Each x) = x
  |]

lambda :: Macro Expr
macro lambda = \(Each x) -> x

nested :: Macro ([Con] -> Expr)
macro nested cs = \case
  Just (Each C) | C <- cs -> 1

asPattern :: Macro ([Con] -> Expr)
macro asPattern cs = \case
  w@(Each C) | C <- cs -> w
