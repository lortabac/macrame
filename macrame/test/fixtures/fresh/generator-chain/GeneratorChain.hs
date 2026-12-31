{-# LANGUAGE TemplateHaskellQuotes #-}

-- The list of a generator: a chain can't end in a fresh list.
module GeneratorChain where

import Macrame

data P = P Int Int

one :: Macro ([Ty] -> Expr)
macro one tys = \(P (Spread xs)) -> each [ x | x <- 1 : xs ]
  where xs = freshLocals tys

local :: Macro ([Ty] -> Expr)
macro local tys = \(P (Spread xs)) -> each [ x | y <- xs, x <- y : xs ]
  where xs = freshLocals tys

twoHeads :: Macro ([Ty] -> Expr)
macro twoHeads tys = \(P (Spread xs)) -> each [ x | x <- 1 : 2 : xs ]
  where xs = freshLocals tys

parenthesised :: Macro ([Ty] -> Expr)
macro parenthesised tys = \(P (Spread xs)) -> each [ x | x <- 1 : (xs) ]
  where xs = freshLocals tys

nestedChain :: Macro ([Ty] -> Expr)
macro nestedChain tys = \(P (Spread xs)) -> each [ x | x <- 1 : (2 : xs) ]
  where xs = freshLocals tys

notAList :: Macro (Expr -> [Ty] -> Expr)
macro notAList e tys = \(P (Spread xs)) -> each [ x | x <- 1 : e ] : each [ y | y <- xs ]
  where xs = freshLocals tys
