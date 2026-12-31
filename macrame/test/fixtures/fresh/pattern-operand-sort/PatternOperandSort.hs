-- The operand of a Spread in a pattern is not a fresh list: one macro
-- per operand.
module PatternOperandSort where

import Macrame

listOfTypes :: Macro ([Ty] -> Expr)
macro listOfTypes tys = \(P (Spread tys)) -> 1

expression :: Macro (Expr -> Expr)
macro expression e = \(P (Spread e)) -> 1

uppercaseVariable :: Macro (Con -> Expr)
macro uppercaseVariable C = \(P (Spread C)) -> 1

loopVariable :: Macro ([Expr] -> Expr)
macro loopVariable es = each [ \(P (Spread e)) -> 1 | e <- es ]

namePlaceholder :: Macro (Var -> Expr)
macro namePlaceholder v = \(P (Spread n)) -> 1
  where n = v

stringPlaceholder :: Macro (Var -> Expr)
macro stringPlaceholder v = \(P (Spread s)) -> 1
  where s = show v

unbound :: Macro (Expr -> Expr)
macro unbound v = case v of P (Spread ys) -> 1

localBinder :: Macro (Expr -> Expr)
macro localBinder v = \ys -> case v of P (Spread ys) -> 1

uppercase :: Macro (Expr -> Expr)
macro uppercase v = case v of P (Spread Xs) -> 1

inLoop :: Macro ([Expr] -> Expr)
macro inLoop ns = each [ \(P (Spread ys)) -> n | n <- ns ]

inner :: Macro (Expr -> Expr)
macro inner e = e

inArgument :: Macro ([Ty] -> Expr)
macro inArgument tys = expand inner (\(P (Spread tys)) -> 1)

localBinderInLoop :: Macro ([Expr] -> Expr)
macro localBinderInLoop ns = \ys -> each [ \(P (Spread ys)) -> n | n <- ns ]
