-- The chain of limits/chain, in one module: the quoted line comes from
-- the module's own source.
module Local where

import Macrame (Expr, Macro, Var)

labelled :: Macro ([Var] -> Expr)
macro labelled [] = 1

checked :: Macro (Var -> Expr)
macro checked name = expand labelled [name]

accountId :: Int
accountId = 1

bad :: Int
bad = expand checked accountId
