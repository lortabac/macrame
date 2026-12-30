{-# LANGUAGE Arrows #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Each Spread in a pattern gets one error, the first that applies. The
-- last macro has two.
module PatternOneError where

import Macrame

placeFirst :: Macro (Expr -> Expr)
macro placeFirst v = \(Spread _) -> v

definitionFirst :: Macro (Expr -> Decls)
macro definitionFirst v = [d|
    C (Spread _) = v
  |]

hiddenFirst :: Macro (Expr -> Expr)
macro hiddenFirst v = proc (Spread _) -> v -< 1

hiddenGenerator :: Macro (Expr -> [Expr] -> Expr)
macro hiddenGenerator v vs = proc y -> v -< each [ 1 | Spread _ <- vs ]

spreadInside :: Macro (Expr -> Expr)
macro spreadInside v = case v of C (Spread (D (Spread xs))) -> 1

misplacedEach :: Macro (Expr -> Expr)
macro misplacedEach v = \(Each D (Spread _)) -> v

two :: Macro (Expr -> Expr)
macro two v = case v of C (Spread _) (Spread 1) -> 1
