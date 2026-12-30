-- With an empty list, a let binding binds nothing: GHC warns.
module PatternEmptyBinding where

import Macrame

data U = U

emptyLet :: Macro (Expr -> [Ty] -> Expr)
macro emptyLet v tys = let U (Spread xs) = v in 1
  where xs = freshLocals tys

useEmptyLet :: U -> Int
useEmptyLet u = expand emptyLet u []
