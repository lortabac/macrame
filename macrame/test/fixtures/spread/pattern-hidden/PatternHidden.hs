{-# LANGUAGE Arrows #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskell #-}

-- Spread in a pattern inside arrow notation, a splice or a pattern
-- synonym: one macro per case. The arguments of an expand in there are
-- refused too. No splice runs.
module PatternHidden where

import Macrame

procArgument :: Macro (Expr -> Expr)
macro procArgument v = proc (C (Spread xs)) -> v -< 1

procDo :: Macro (Expr -> Expr)
macro procDo v = proc y -> do { C (Spread xs) <- v -< y; v -< 1 }

procCase :: Macro (Expr -> Expr)
macro procCase v = proc y -> case y of { C (Spread xs) -> v -< 1 }

procExpand :: Macro (Expr -> Expr)
macro procExpand v = proc y -> v -< expand m (\(C (Spread xs)) -> 1)

procLoop :: Macro (Expr -> [Expr] -> Expr)
macro procLoop v vs = proc y -> v -< each [ \(C (Spread xs)) -> x | x <- vs ]

procGeneratorList :: Macro (Expr -> Expr)
macro procGeneratorList v = proc y -> v -< each [ x | x <- [\(C (Spread xs)) -> 1] ]

splice :: Macro (Expr -> Expr)
macro splice v = $(f (\(C (Spread xs)) -> v))

typedSplice :: Macro (Expr -> Expr)
macro typedSplice v = $$(f (\(C (Spread xs)) -> v))

spliceExpand :: Macro (Expr -> Expr)
macro spliceExpand v = $(expand m (\(C (Spread xs)) -> v))

typeSplice :: Macro Ty
macro typeSplice = [t| Maybe $(f (\(C (Spread xs)) -> 1)) |]

patternSplice :: Macro (Expr -> Expr)
macro patternSplice v = case v of $(f (\(C (Spread xs)) -> 1)) -> 1

signatureSplice :: Macro (Expr -> Expr)
macro signatureSplice v = case v of (y :: $(f (\(C (Spread xs)) -> 1))) -> y

spliceLine :: Macro (Expr -> Decls)
macro spliceLine v = [d|
    $(f (\(C (Spread xs)) -> v))
  |]

bareLine :: Macro (Expr -> Decls)
macro bareLine v = [d|
    f (\(C (Spread xs)) -> v)
  |]

synonym :: Macro (Expr -> Decls)
macro synonym v = [d|
    pattern P xs = C (Spread xs)
    x = v
  |]

synonymOneWay :: Macro (Expr -> Decls)
macro synonymOneWay v = [d|
    pattern P xs <- C (Spread xs)
    x = v
  |]

synonymWhere :: Macro (Expr -> Decls)
macro synonymWhere v = [d|
    pattern P x <- C x where
      P (Spread xs) = C v
  |]

synonymExpand :: Macro (Expr -> Decls)
macro synonymExpand v = [d|
    pattern P x <- C x where
      P x = expand m (\(C (Spread xs)) -> v)
  |]
