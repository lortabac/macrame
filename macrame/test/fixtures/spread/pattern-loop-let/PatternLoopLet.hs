{-# LANGUAGE Arrows #-}
{-# LANGUAGE BangPatterns #-}

-- Spread in a loop's let, or in the where of a clause: only a name
-- binding can stand there. One macro per case.
module PatternLoopLet where

import Macrame

constructor :: Macro ([Expr] -> Expr)
macro constructor vs = each [ w | w <- vs, let C (Spread xs) = w ]

wholePattern :: Macro ([Expr] -> Expr)
macro wholePattern vs = each [ w | w <- vs, let Spread xs = w ]

bang :: Macro ([Expr] -> Expr)
macro bang vs = each [ w | w <- vs, let !(C (Spread xs)) = w ]

wildcard :: Macro ([Expr] -> Expr)
macro wildcard vs = each [ w | w <- vs, let C (Spread _) = w ]

inProc :: Macro ([Expr] -> Expr)
macro inProc vs = proc y -> f -< each [ w | w <- vs, let C (Spread xs) = w ]

clauseWhere :: Macro (Expr -> Expr)
macro clauseWhere v = v
  where C (Spread xs) = v
