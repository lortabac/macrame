{-# LANGUAGE TemplateHaskellQuotes #-}
-- A signature and a shape name a type that a line of the module
-- generates. The plugin can't see it and suspends the macros; GHC
-- resolves the name, and the comparison reports it.
module GeneratedType where

import Macrame

mkGen :: Macro (Con -> Decls)
macro mkGen T = [d| data T = T |]

m :: Macro (Gen -> Expr)
macro m _ = 1

data Meta = Opt Gen

n :: Macro (Expr -> Expr)
macro n (x :@ Opt) = x

expand mkGen Gen

x = expand m Gen
y = expand n 1
