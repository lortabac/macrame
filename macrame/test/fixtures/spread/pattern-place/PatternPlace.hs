{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}

-- Spread in a pattern can only be an argument of a constructor in prefix
-- form: one macro per case.
module PatternPlace where

import Macrame

equation :: Macro (Expr -> Decls)
macro equation v = [d|
    f (Spread xs) = v
  |]

infixLeft :: Macro (Expr -> Decls)
macro infixLeft v = [d|
    Spread xs <+> y = v
  |]

infixRight :: Macro (Expr -> Decls)
macro infixRight v = [d|
    y <+> Spread xs = v
  |]

infixInParentheses :: Macro (Expr -> Decls)
macro infixInParentheses v = [d|
    (Spread xs <+> y) z = v
  |]

instanceMethod :: Macro (Expr -> Decls)
macro instanceMethod v = [d|
    instance K T where
      f (Spread xs) = v
  |]

lambda :: Macro (Expr -> Expr)
macro lambda v = \(Spread xs) -> v

alternative :: Macro (Expr -> Expr)
macro alternative v = case v of Spread xs -> 1

cases :: Macro (Expr -> Expr)
macro cases v = \cases (Spread xs) y -> v

doGenerator :: Macro (Expr -> Expr)
macro doGenerator v = do { Spread xs <- v; w }

comprehension :: Macro (Expr -> Expr)
macro comprehension v = [ 1 | Spread xs <- v ]

patternGuard :: Macro (Expr -> Expr)
macro patternGuard v = case v of { y | Spread xs <- y -> 1 }

localLet :: Macro (Expr -> Expr)
macro localLet v = let Spread xs = v in 1

tuple :: Macro (Expr -> Expr)
macro tuple v = case v of (Spread xs, y) -> 1

unboxedTuple :: Macro (Expr -> Expr)
macro unboxedTuple v = case v of (# Spread xs, y #) -> 1

unboxedSum :: Macro (Expr -> Expr)
macro unboxedSum v = case v of (# Spread xs | #) -> 1

list :: Macro (Expr -> Expr)
macro list v = case v of [Spread xs, y] -> 1

record :: Macro (Expr -> Expr)
macro record v = case v of C {f = Spread xs} -> 1

operatorLeft :: Macro (Expr -> Expr)
macro operatorLeft v = case v of Spread xs :+ y -> 1

operatorRight :: Macro (Expr -> Expr)
macro operatorRight v = case v of y :+ Spread xs -> 1

backticksLeft :: Macro (Expr -> Expr)
macro backticksLeft v = case v of Spread xs `C` y -> 1

backticksRight :: Macro (Expr -> Expr)
macro backticksRight v = case v of y `C` Spread xs -> 1

metadata :: Macro (Expr -> Expr)
macro metadata v = \(x :@ Spread a) -> v

bang :: Macro (Expr -> Expr)
macro bang v = case v of C !(Spread xs) -> 1

lazy :: Macro (Expr -> Expr)
macro lazy v = case v of C ~(Spread xs) -> 1

asPattern :: Macro (Expr -> Expr)
macro asPattern v = case v of C a@(Spread xs) -> 1

viewPattern :: Macro (Expr -> Expr)
macro viewPattern v = case v of C (f -> Spread xs) -> 1

signature :: Macro (Expr -> Expr)
macro signature v = case v of C (Spread xs :: T) -> 1

eachAlternative :: Macro ([Expr] -> Expr)
macro eachAlternative vs = case 1 of Each (Spread xs) | v <- vs -> v

eachEquation :: Macro ([Expr] -> Decls)
macro eachEquation vs = [d|
    each f (Spread xs) | v <- vs = v
  |]
