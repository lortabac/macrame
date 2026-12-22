-- A macro whose shape B sees only through a SOURCE import. The import
-- serves only the macro: marking it used is a later task.
module B (x, pair) where

import {-# SOURCE #-} A (P (..))
import Macrame (Expr, Macro)

pair :: Macro (P -> Expr)
macro pair (P a b) = (a, b)

x :: (Int, Int)
x = expand pair (P 1 2)
