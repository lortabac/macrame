-- A name in scope nowhere at top level is not a capture.
module Nowhere where

import Macrame

call :: Macro Expr
macro call = helper 1

f :: (Int -> Int) -> Int
f helper = expand call
