{-# LANGUAGE TemplateHaskellQuotes #-}

-- One fresh list in two Spreads: one macro per case. The error is at the
-- later one.
module PatternTwice where

import Macrame

data Pos = Pos Con [Ty]

onePattern :: Macro (Expr -> [Ty] -> Expr)
macro onePattern v tys = case v of (P (Spread xs), P (Spread xs)) -> 1
  where xs = freshLocals tys

twoAlternatives :: Macro (Expr -> [Ty] -> Expr)
macro twoAlternatives v tys = case v of { P (Spread xs) -> 1; Q (Spread xs) -> 2 }
  where xs = freshLocals tys

nestedLambdas :: Macro ([Ty] -> Expr)
macro nestedLambdas tys = \(P (Spread xs)) -> \(P (Spread xs)) -> 1
  where xs = freshLocals tys

three :: Macro ([Ty] -> Expr)
macro three tys = \(P (Spread xs)) (P (Spread xs)) (P (Spread xs)) -> 1
  where xs = freshLocals tys

loopAndOutside :: Macro ([Ty] -> [Expr] -> Expr)
macro loopAndOutside tys ns =
  \(P (Spread xs)) -> each [ \(P (Spread xs)) -> n | n <- ns ]
  where xs = freshLocals tys

inOneLoop :: Macro ([Pos] -> Expr)
macro inOneLoop cons =
  each [ \(C (Spread xs)) (C (Spread xs)) -> 1 | Pos C tys <- cons, let xs = freshLocals tys ]

inner :: Macro (Expr -> Expr)
macro inner e = e

argumentAndBody :: Macro ([Ty] -> Expr)
macro argumentAndBody tys = \(P (Spread xs)) -> expand inner (\(P (Spread xs)) -> 1)
  where xs = freshLocals tys

-- In these the later one is walked first.
whereAfter :: Macro ([Ty] -> Decls)
macro whereAfter tys = [d|
    f = \(P (Spread xs)) -> 1
      where P (Spread xs) = f
  |]
  where xs = freshLocals tys

statement :: Macro ([Ty] -> Expr)
macro statement tys = do { P (Spread xs) <- g (\(P (Spread xs)) -> 1); h }
  where xs = freshLocals tys

generatorList :: Macro ([Ty] -> Expr)
macro generatorList tys =
  each [ \(P (Spread xs)) -> y | y <- [\(P (Spread xs)) -> 1] ]
  where xs = freshLocals tys

innerLoop :: Macro ([Pos] -> [Expr] -> Expr)
macro innerLoop cons ns =
  each
    [ (\(C (Spread xs)) -> 1, each [ \(C (Spread xs)) -> n | n <- ns ])
    | Pos C tys <- cons, let xs = freshLocals tys
    ]
