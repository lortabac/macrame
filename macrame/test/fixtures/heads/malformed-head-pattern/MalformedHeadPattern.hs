{-# LANGUAGE ViewPatterns, NPlusKPatterns, MagicHash, UnboxedTuples #-}
{-# LANGUAGE TypeAbstractions, ExplicitNamespaces, RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskell #-}

-- Patterns a macro clause can't have.
module MalformedHeadPattern where

import Macrame (Expr, Macro)

m :: Macro (Expr -> Expr)
macro m !x = 1
macro m ~x = 1
macro m (v -> p) = 1
macro m (Rec {}) = 1
macro m (Rec {f = x}) = 1
macro m (x :| xs) = 1
macro m (x `Pair` y) = 1
macro m (x M.:@ y) = 1
macro m @a = 1
macro m (type a) = 1
macro m (# a, b #) = 1
macro m (n+1) = 1
macro m $(p) = 1
macro m (C @t x) = 1
macro m 1# = 1
