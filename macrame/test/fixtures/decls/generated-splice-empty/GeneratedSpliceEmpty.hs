{-# LANGUAGE TemplateHaskell #-}

-- A generated splice that gives nothing, then a real splice: GHC's
-- group between them is empty, and still belongs to the use's segment.
-- The names after the real splice are compared with their own group.
module GeneratedSpliceEmpty where

import Macrame

withSplice :: Macro (Con -> Decls)
macro withSplice N = [d|
    data N = N
    pure []
  |]

tagged :: Macro (Expr -> Expr)
macro tagged x = x

expand withSplice T

$(pure [])

data Meta = Opt

v :: Int
v = expand tagged (1 :@ Opt)
