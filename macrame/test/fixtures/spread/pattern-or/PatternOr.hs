{-# LANGUAGE OrPatterns #-}

-- Spread in an or-pattern. GHC has them from 9.12.
module PatternOr where

import Macrame

orPattern :: Macro (Expr -> Expr)
macro orPattern v = case v of C (Spread xs; y) -> 1
