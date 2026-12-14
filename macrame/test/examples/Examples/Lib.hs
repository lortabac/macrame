-- | Macros that other modules use: swap and allOf, and pub, whose body
-- expands a macro this module does not export.
module Examples.Lib (swap, allOf, pub) where

import Macrame (Expr, Macro)

-- | The two parts, the other way round.
swap :: Macro ((Expr, Expr) -> Expr)

macro swap (a, b) = (b, a)

-- | Whether every element holds.
allOf :: Macro ([Expr] -> Expr)

macro allOf [] = True
macro allOf (x : xs) = x && expand allOf xs

-- | One more.
helper :: Macro (Expr -> Expr)

macro helper x = x + 1

-- | Two more.
pub :: Macro (Expr -> Expr)

macro pub x = expand helper (expand helper x)
