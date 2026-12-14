{-# LANGUAGE TemplateHaskellQuotes #-}

-- A declaration macro used as an argument.
module AsArgument where

import Macrame

nothing :: Macro Decls
macro nothing = [d| |]

f :: Macro (Expr -> Expr)
macro f x = x

y :: Int
y = expand f (expand nothing)
