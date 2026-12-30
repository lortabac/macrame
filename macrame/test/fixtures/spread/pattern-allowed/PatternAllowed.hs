{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE ViewPatterns #-}

-- The one form of Spread in a pattern that is meant to work, in every
-- place. It is not implemented yet. One macro per case.
module PatternAllowed where

import Macrame

alternative :: Macro (Expr -> Expr)
macro alternative v = case v of C (Spread xs) -> 1

lambdaCase :: Macro (Expr -> Expr)
macro lambdaCase v = \case C (Spread xs) -> v

cases :: Macro (Expr -> Expr)
macro cases v = \cases (C (Spread xs)) y -> v

lambda :: Macro (Expr -> Expr)
macro lambda v = \(C (Spread xs)) -> v

equation :: Macro (Expr -> Decls)
macro equation v = [d|
    f (C (Spread xs)) = v
  |]

instanceMethod :: Macro (Expr -> Decls)
macro instanceMethod v = [d|
    instance K T where
      f (C (Spread xs)) = v
  |]

localLet :: Macro (Expr -> Expr)
macro localLet v = let C (Spread xs) = v in 1

bangLet :: Macro (Expr -> Expr)
macro bangLet v = let !(C (Spread xs)) = v in 1

localWhere :: Macro (Expr -> Decls)
macro localWhere v = [d|
    f = 1
      where C (Spread xs) = v
  |]

doGenerator :: Macro (Expr -> Expr)
macro doGenerator v = do { C (Spread xs) <- v; w }

comprehension :: Macro (Expr -> Expr)
macro comprehension v = [ 1 | C (Spread xs) <- v ]

patternGuard :: Macro (Expr -> Expr)
macro patternGuard v = case v of { y | C (Spread xs) <- y -> 1 }

inTuple :: Macro (Expr -> Expr)
macro inTuple v = case v of (C (Spread xs), D (Spread ys)) -> 1

amongOthers :: Macro (Expr -> Expr)
macro amongOthers v = case v of C a (Spread xs) _ -> 1

eachAlternative :: Macro ([Expr] -> Expr)
macro eachAlternative vs = case 1 of Each C (Spread xs) | v <- vs -> v

eachEquation :: Macro ([Expr] -> Decls)
macro eachEquation vs = [d|
    each f (C (Spread xs)) | v <- vs = v
  |]

eachWhere :: Macro ([Expr] -> Decls)
macro eachWhere vs = [d|
    each f y | v <- vs = v
      where C (Spread xs) = y
  |]

wordInParentheses :: Macro (Expr -> Expr)
macro wordInParentheses v = case v of C (Spread (xs)) -> 1

twoParentheses :: Macro (Expr -> Expr)
macro twoParentheses v = case v of C ((Spread xs)) -> 1

typeArgument :: Macro (Expr -> Expr)
macro typeArgument v = case v of C @t (Spread xs) -> 1

uppercase :: Macro (Expr -> Expr)
macro uppercase v = case v of C (Spread Xs) -> 1

generatorList :: Macro (Expr -> Expr)
macro generatorList v = each [ y | y <- [\(C (Spread xs)) -> v] ]

viewFunction :: Macro (Expr -> Decls)
macro viewFunction v = [d|
    D ((\(C (Spread xs)) -> 1) -> y) = v
  |]

lineArgument :: Macro (Expr -> Decls)
macro lineArgument v = [d|
    expand m (\(C (Spread xs)) -> v)
  |]
