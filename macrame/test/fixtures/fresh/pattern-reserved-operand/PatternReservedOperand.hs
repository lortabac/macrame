-- A reserved word as the operand of a Spread in a pattern: one macro per
-- word.
module PatternReservedOperand where

import Macrame

lowerEach :: Macro (Expr -> Expr)
macro lowerEach v = case v of P (Spread each) -> 1

lowerSpread :: Macro (Expr -> Expr)
macro lowerSpread v = case v of P (Spread spread) -> 1

upperEach :: Macro (Expr -> Expr)
macro upperEach v = case v of P (Spread Each) -> 1

upperSpread :: Macro (Expr -> Expr)
macro upperSpread v = case v of P (Spread Spread) -> 1

expandWord :: Macro (Expr -> Expr)
macro expandWord v = case v of P (Spread expand) -> 1

macroWord :: Macro (Expr -> Expr)
macro macroWord v = case v of P (Spread macro) -> 1
