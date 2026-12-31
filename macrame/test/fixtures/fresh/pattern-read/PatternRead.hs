-- Reads of a fresh list that a pattern binds: a generator can, a spread
-- can't yet.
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

-- With a second Spread of the list too: only the read is reported.
twice :: Macro ([Ty] -> Expr)
macro twice tys = \(P (Spread xs)) (P (Spread xs)) -> P (spread xs)
  where xs = freshLocals tys
