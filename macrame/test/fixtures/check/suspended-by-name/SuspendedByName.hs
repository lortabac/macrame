-- Suspension spreads through macros passed by name, too.
module SuspendedByName where
import Macrame (Expr, Macro)
a :: Macro (Expr -> Exprr)
macro a x = x
applyTo :: Macro (Expr -> Macro (Expr -> Expr) -> Expr)
macro applyTo x k = expand k x          -- head variable after expand: no edge
b :: Macro (Macro (Expr -> Expr))       -- names a by name: suspended
macro b = a
pick :: Macro (Macro Expr -> Expr)
macro pick _m = 1
c :: Macro Expr                         -- names b, wrong sort
macro c = expand pick b
c2 :: Macro Expr                        -- arity error; names b
macro c2 = expand pick b 2
h2 :: Macro (Expr -> Macro (Expr -> Expr))
macro h2 = a                            -- 0 patterns, 1 parameter; names a
b2 :: Macro (Expr -> Expr)              -- expands a: suspended
macro b2 x = expand a x
d :: Macro Expr                         -- checks clean; passes b2 by name
macro d = expand applyTo 1 b2
x = expand applyTo 1 c                  -- c passed by name
z = expand c 1                          -- arity error
z2 = expand d 1                         -- arity error
v4 = expand applyTo 1 b 3               -- arity error, with b passed by name
