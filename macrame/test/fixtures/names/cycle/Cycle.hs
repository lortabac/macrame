-- Name bindings that depend on themselves.
module Cycle where

import Macrame

c1 :: Macro (Var -> Var)
macro c1 x = p
  where p = p ++ x

c2 :: Macro (Var -> Var)
macro c2 x = p
  where
    p = q ++ x
    q = capitalize p
