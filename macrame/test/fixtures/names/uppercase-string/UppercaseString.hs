-- A string placeholder must be lowercase.
module UppercaseString where

import Macrame

u1 :: Macro (Var -> Str)
macro u1 f = Label
  where Label = show f
