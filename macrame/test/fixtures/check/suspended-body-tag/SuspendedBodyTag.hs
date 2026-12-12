-- A metadata tag in a body whose type GHC will reject suspends the
-- macro, even where the check doesn't reach the tag.
module SuspendedBodyTag where
import Macrame (Expr, Macro)
data Meta = Opt Feild
f2 :: Macro (Expr -> Expr -> Expr)
macro f2 x _y = x
m :: Macro (Expr -> Expr)       -- tag the check can't reach (arity error)
macro m x = expand f2 (x :@ Opt)
o :: Macro (Expr -> Expr)       -- the reader rejects Nope, Opt suspends
macro o x = x :@ Opt :@ Nope
n :: Macro Expr                 -- expands m
macro n = expand m 1 2
y = expand m 1 2
