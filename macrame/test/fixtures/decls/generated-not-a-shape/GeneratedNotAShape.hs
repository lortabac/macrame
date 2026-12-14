{-# LANGUAGE TemplateHaskellQuotes #-}

-- A constructor that only an expansion declares is not a tag.
module GeneratedNotAShape where

import Macrame

unit :: Macro (Con -> Decls)
macro unit N = [d| data N = N |]

tagged :: Macro (Expr -> Expr)
macro tagged x = x

expand unit Gen

v :: Int
v = expand tagged (1 :@ Gen)
