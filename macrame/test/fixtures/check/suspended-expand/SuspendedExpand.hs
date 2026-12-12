{-# LANGUAGE TemplateHaskellQuotes #-}
-- Suspension spreads to every macro whose clauses expand a suspended
-- one, and to the uses that involve one. Only GHC's error is left.
module SuspendedExpand where
import Macrame (Expr, Macro, Var)
a :: Macro (Expr -> Exprr)
macro a x = x
f :: Macro (Expr -> Expr)
macro f x = x
b :: Macro (Expr -> Expr)      -- expands a: suspended
macro b x = expand a x
c :: Macro Expr                -- expands b (arity error)
macro c = expand b 1 2
d :: Macro (Var -> Expr)       -- head error; expands a
macro d [v] = expand a v
e :: Macro Expr                -- quotation in expand; expands a
macro e = expand a [p| x |]
h :: Macro (Expr -> Expr)      -- 0 patterns, 1 parameter; expands a
macro h = expand a 1
gd :: Macro (Expr -> Expr)     -- guarded clause; expands a in the guard part
macro gd x | True = expand a x
y = expand b 1 2               -- use of a suspended macro (arity error)
w = expand b (x :@ Nope)       -- unknown tag in such a use
q = expand b [p| x |]          -- quotation in such a use
v = expand f (expand b (x :@ Nope))  -- nested use of b
v2 = expand f (expand b 1) 2   -- arity error of f, with b nested
v3 = expand nope (expand b 1)  -- unknown macro, with b nested
