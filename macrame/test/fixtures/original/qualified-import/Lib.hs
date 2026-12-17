-- A body writes Map.insert, under Lib's qualifier.
module Lib (add) where

import Data.Map qualified as Map
import Macrame (Expr, Macro)

add :: Macro (Expr -> Expr -> Expr)
macro add k m = Map.insert k () m
