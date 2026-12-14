{-# LANGUAGE TemplateHaskellQuotes #-}

-- The signature and clauses of m stand before a use; the type of their
-- tag is declared after it.
module SegmentClauseSignature where

import Macrame

nothing :: Macro Decls
macro nothing = [d| |]

m :: Macro (Expr -> Expr)
macro m (x :@ Opt) = x
macro m x = x

expand nothing

data Meta = Opt

v :: Int
v = expand m (1 :@ Opt)
