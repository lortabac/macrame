{-# LANGUAGE TemplateHaskellQuotes #-}
-- Only a shape, reached through a tag, names the generated type.
module GeneratedTypeTag where

import Macrame

mkGen :: Macro (Con -> Decls)
macro mkGen T = [d| data T = T |]

data Meta = Opt Gen

n :: Macro (Expr -> Expr)
macro n (x :@ Opt) = x

expand mkGen Gen

y = expand n 1
