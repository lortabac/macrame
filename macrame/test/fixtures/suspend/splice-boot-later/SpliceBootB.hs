-- A macro whose shape B sees only through a SOURCE import.
module SpliceBootB (x, pair) where

import {-# SOURCE #-} SpliceBootA (P (..))
import Macrame (Expr, Macro)

pair :: Macro (P -> Expr)
macro pair (P a b) = (a, b)

x :: (Int, Int)
x = expand pair (P 1 2)
