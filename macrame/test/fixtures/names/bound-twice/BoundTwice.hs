-- Placeholders with the name of a head variable or of another
-- placeholder.
module BoundTwice where

import Macrame

b1 :: Macro (Var -> Var)
macro b1 x = x
  where x = "a"

b2 :: Macro (Var -> Var)
macro b2 x = p
  where
    p = x
    p = "b"

b3 :: Macro (Con -> Con)
macro b3 T = T
  where T = "A"
