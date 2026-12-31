{-# LANGUAGE TemplateHaskellQuotes #-}

-- Loop variables over a fresh list that nothing reads.
module GeneratorUnused where

import Macrame

data P = P Int Int

plain :: Macro ([Ty] -> Expr)
macro plain tys = \(P (Spread xs)) -> each [ 1 | x <- xs ]
  where xs = freshLocals tys

underscored :: Macro ([Ty] -> Expr)
macro underscored tys = \(P (Spread xs)) -> each [ 1 | _x <- xs ]
  where xs = freshLocals tys

wild :: Macro ([Ty] -> Expr)
macro wild tys = \(P (Spread xs)) -> each [ 1 | _ <- xs ]
  where xs = freshLocals tys

asPattern :: Macro ([Ty] -> Expr)
macro asPattern tys = \(P (Spread xs)) -> each [ x | y@x <- xs ]
  where xs = freshLocals tys

boundOnly :: Macro ([Ty] -> Expr)
macro boundOnly tys = \(P (Spread xs)) -> 1
  where xs = freshLocals tys
