{-# LANGUAGE TemplateHaskellQuotes #-}

-- A declaration macro passed by name.
module ByName where

import Macrame

zero :: Macro (Var -> Decls)
macro zero v = [d|
    v :: Int
    v = 0
  |]

apply2 :: Macro (Macro (Var -> Decls) -> Var -> Var -> Decls)
macro apply2 k a b = [d|
    expand k a
    expand k b
  |]

expand apply2 zero p q

pq :: Int
pq = p + q
