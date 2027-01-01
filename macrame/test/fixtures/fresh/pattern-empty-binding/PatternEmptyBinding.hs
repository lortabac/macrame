{-# LANGUAGE TemplateHaskellQuotes #-}

-- With an empty list, a let or where binding binds nothing: GHC warns.
module PatternEmptyBinding where

import Macrame

data U = U

emptyLet :: Macro (Expr -> [Ty] -> Expr)
macro emptyLet v tys = let U (Spread xs) = v in 1
  where xs = freshLocals tys

useEmptyLet :: U -> Int
useEmptyLet u = expand emptyLet u []

emptyWhere :: Macro (Var -> [Ty] -> Decls)
macro emptyWhere f tys = [d|
    f u = 1
      where U (Spread xs) = u
  |]
  where xs = freshLocals tys

useEmptyWhere :: U -> Int
expand emptyWhere useEmptyWhere []
