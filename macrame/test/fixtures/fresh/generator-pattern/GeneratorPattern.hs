{-# LANGUAGE TemplateHaskellQuotes #-}

-- Patterns of a generator over a fresh list that its sort doesn't allow.
-- The last macro is right.
module GeneratorPattern where

import Macrame

data P = P Int Int

data T = T

m1 :: Macro ([Ty] -> Expr)
macro m1 tys = \(P (Spread xs)) -> each [ 1 | (x, y) <- xs ]
  where xs = freshLocals tys

m2 :: Macro ([Ty] -> Expr)
macro m2 tys = \(P (Spread xs)) -> each [ 1 | [x] <- xs ]
  where xs = freshLocals tys

m3 :: Macro ([Ty] -> Expr)
macro m3 tys = \(P (Spread xs)) -> each [ 1 | x : _ <- xs ]
  where xs = freshLocals tys

m4 :: Macro ([Ty] -> Expr)
macro m4 tys = \(P (Spread xs)) -> each [ 1 | "a" <- xs ]
  where xs = freshLocals tys

m5 :: Macro ([Ty] -> Expr)
macro m5 tys = \(P (Spread xs)) -> each [ 1 | 1 <- xs ]
  where xs = freshLocals tys

m6 :: Macro ([Ty] -> Expr)
macro m6 tys = \(P (Spread xs)) -> each [ 1 | C x <- xs ]
  where xs = freshLocals tys

m7 :: Macro ([Ty] -> Expr)
macro m7 tys = \(P (Spread xs)) -> each [ 1 | X <- xs ]
  where xs = freshLocals tys

m8 :: Macro ([Ty] -> Expr)
macro m8 tys = \(P (Spread xs)) -> each [ 1 | (x :: t) <- xs ]
  where xs = freshLocals tys

m9 :: Macro ([Ty] -> Expr)
macro m9 tys = \(P (Spread xs)) -> each [ 1 | () <- xs ]
  where xs = freshLocals tys

m10 :: Macro ([Ty] -> Expr)
macro m10 tys = \(P (Spread xs)) -> each [ 1 | x :@ T <- xs ]
  where xs = freshLocals tys

m11 :: Macro ([Ty] -> Expr)
macro m11 tys = \(P (Spread xs)) -> each [ 1 | !x <- xs ]
  where xs = freshLocals tys

m12 :: Macro ([Ty] -> Expr)
macro m12 tys = \(P (Spread xs)) -> each [ 1 | (y@(x, _)) <- xs ]
  where xs = freshLocals tys

m13 :: Macro ([Ty] -> Expr)
macro m13 tys = \(P (Spread xs)) -> each [ 1 | (x) <- xs ]
  where xs = freshLocals tys
