-- A qualified name in a name expression.
module ArgumentNotAName where

import Macrame

getter :: Macro (Var -> Var)
macro getter field = getField
  where getField = "get" ++ capitalize field

n :: Int
n = (expand getter M.size) 1
