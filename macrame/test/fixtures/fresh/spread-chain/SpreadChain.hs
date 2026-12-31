{-# LANGUAGE TemplateHaskellQuotes #-}

-- The list of a spread: a chain can't end in a fresh list.
module SpreadChain where

import Macrame

data P = P Int Int

count :: Macro ([Expr] -> Expr)
macro count es = each [ show e | e <- es ]

listy :: Macro ([a] -> Expr)
macro listy _as = 1

inCode :: Macro ([Ty] -> Expr)
macro inCode tys = \(P (Spread xs)) -> P (spread (1 : xs))
  where xs = freshLocals tys

local :: Macro ([Ty] -> Expr)
macro local tys = \(P (Spread xs)) -> each [ id (spread (x : xs)) | x <- xs ]
  where xs = freshLocals tys

inTerm :: Macro ([Ty] -> Expr)
macro inTerm tys = \(P (Spread xs)) -> expand count [spread (1 : xs)]
  where xs = freshLocals tys

twoHeads :: Macro ([Ty] -> Expr)
macro twoHeads tys = \(P (Spread xs)) -> [spread (1 : 2 : xs)]
  where xs = freshLocals tys

parenthesised :: Macro ([Ty] -> Expr)
macro parenthesised tys = \(P (Spread xs)) -> [spread (1 : (2 : (xs)))]
  where xs = freshLocals tys

inType :: Macro ([Ty] -> Ty)
macro inType tys = [t| Either (spread (Int : xs)) |]
  where xs = freshLocals tys

atVar :: Macro (Var -> [Ty] -> [Var])
macro atVar v tys = [spread (v : xs)]
  where xs = freshLocals tys

-- At a sort variable.
alone :: Macro ([Ty] -> Expr)
macro alone tys = \(P (Spread xs)) -> expand listy [spread (1 : xs)]
  where xs = freshLocals tys

withExprs :: Macro ([Expr] -> [Ty] -> Expr)
macro withExprs es tys = \(P (Spread xs)) -> expand listy [spread es, spread (1 : xs)]
  where xs = freshLocals tys

localWithExprs :: Macro ([Expr] -> [Ty] -> Expr)
macro localWithExprs es tys = \(P (Spread xs)) ->
  each [ expand listy [spread (x : xs), spread es] | x <- xs ]
  where xs = freshLocals tys

withVars :: Macro ([Var] -> [Ty] -> Expr)
macro withVars vs tys = \(P (Spread xs)) -> expand listy [spread vs, spread (1 : xs)]
  where xs = freshLocals tys

-- Another wrong tail keeps the header of the list.
notAList :: Macro (Expr -> [Ty] -> Expr)
macro notAList e tys = \(P (Spread xs)) -> id (spread (1 : e)) (spread xs)
  where xs = freshLocals tys
