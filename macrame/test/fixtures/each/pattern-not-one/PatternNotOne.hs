{-# LANGUAGE LambdaCase #-}

-- What follows Each must be one pattern, or a constructor and its
-- arguments: one macro per case.
module PatternNotOne where

import Macrame

variableFirst :: Macro ([Con] -> Expr)
macro variableFirst cs = \case
  Each x y | C <- cs -> (x, y, C)

appliedFirst :: Macro ([Con] -> Expr)
macro appliedFirst cs = \case
  Each (Just a) b | C <- cs -> (a, b, C)
