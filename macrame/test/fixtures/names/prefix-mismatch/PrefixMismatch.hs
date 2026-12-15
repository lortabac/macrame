-- dropPrefix with a prefix the name doesn't have.
module PrefixMismatch where

import Macrame

labelled :: Macro (Var -> Expr)
macro labelled field = (label, field)
  where label = show (dropPrefix "user" field)

accountId :: String
accountId = "A1"

d :: (String, String)
d = expand labelled accountId
