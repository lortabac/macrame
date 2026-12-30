{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spread in a pattern binding that defines names of the using module:
-- one macro per case.
module PatternDefinition where

import Macrame

topLevel :: Macro (Expr -> Decls)
macro topLevel v = [d|
    C (Spread xs) = v
  |]

inClass :: Macro (Expr -> Decls)
macro inClass v = [d|
    class K a where
      C (Spread xs) = v
  |]

inInstance :: Macro (Expr -> Decls)
macro inInstance v = [d|
    instance K T where
      C (Spread xs) = v
  |]

inTuple :: Macro (Expr -> Decls)
macro inTuple v = [d|
    (C (Spread xs), y) = v
  |]
