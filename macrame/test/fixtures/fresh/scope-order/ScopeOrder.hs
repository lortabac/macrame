{-# LANGUAGE TemplateHaskellQuotes #-}

-- A clause with a sort error shows only that. A second Spread is reported
-- before a read.
module ScopeOrder where

import Macrame

data P = P Int Int

sortErrorFirst :: Macro ([Ty] -> Expr)
macro sortErrorFirst tys = (each [ show x | x <- xs ], id (spread tys))
  where xs = freshLocals tys

twiceAndRead :: Macro ([Ty] -> Expr)
macro twiceAndRead tys = (each [ show x | x <- xs ], \(P (Spread xs)) (P (Spread xs)) -> 0)
  where xs = freshLocals tys
