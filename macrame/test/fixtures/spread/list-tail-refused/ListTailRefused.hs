{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spreads that a ':' chain does not take, in an expression and in a
-- type: one macro per case.
module ListTailRefused where

import Macrame

list :: Macro ([Expr] -> Expr)
macro list xs = [spread xs]

function :: Macro ([Ty] -> Ty)
macro function ts = [t| Either (spread ts) |]

parentheses :: Macro (Expr -> [Expr] -> Expr)
macro parentheses x xs = expand list (x : [(spread xs)])

wrongSort :: Macro (Expr -> [Ty] -> Expr)
macro wrongSort x tys = expand list (x : [spread tys])

operand :: Macro (Expr -> [Expr] -> Expr)
macro operand x xs = expand list (x : spread xs : [])

upper :: Macro (Expr -> [Expr] -> Expr)
macro upper x xs = expand list (x : [Spread xs])

twice :: Macro (Expr -> [Expr] -> Expr)
macro twice x xs = expand list (x : [spread (spread xs)])

tyParentheses :: Macro (Ty -> [Ty] -> Ty)
macro tyParentheses t ts = [t| Maybe (expand function (t : [(spread ts)])) |]

tyParenthesesInTwo :: Macro (Ty -> [Ty] -> Ty)
macro tyParenthesesInTwo t ts =
  [t| Maybe (expand function (t : [Int, (spread ts)])) |]

tyWrongSort :: Macro (Ty -> [Expr] -> Ty)
macro tyWrongSort t es = [t| Maybe (expand function (t : [spread es])) |]

tyOperand :: Macro (Ty -> [Ty] -> Ty)
macro tyOperand t ts = [t| Maybe (expand function (t : spread ts : [])) |]
