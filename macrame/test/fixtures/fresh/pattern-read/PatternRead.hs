-- Reads of a fresh list that a pattern binds, by a generator or by a
-- spread. Only the last macro is an error.
module PatternRead where

import Macrame

exprs :: Macro ([Expr] -> Expr)
macro exprs _es = 1

generator :: Macro ([Ty] -> Expr)
macro generator tys = \(P (Spread xs)) -> each [ x | x <- xs ]
  where xs = freshLocals tys

spreadInCode :: Macro ([Ty] -> Expr)
macro spreadInCode tys = \(P (Spread xs)) -> P (spread xs)
  where xs = freshLocals tys

spreadInList :: Macro ([Ty] -> Expr)
macro spreadInList tys = \(P (Spread xs)) -> expand exprs [spread xs]
  where xs = freshLocals tys

-- With a second Spread of the list too: only the second Spread is reported.
twice :: Macro ([Ty] -> Expr)
macro twice tys = \(P (Spread xs)) (P (Spread xs)) -> P (spread xs)
  where xs = freshLocals tys
