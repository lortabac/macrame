{-# LANGUAGE TemplateHaskellQuotes #-}

-- A loop whose qualifiers are all lets makes one copy.
module LetOnlyLoop where

import Macrame

labels :: Macro (Con -> Expr)
macro labels T = each [ label | let label = show T ]

defined :: Macro (Var -> Decls)
macro defined v = [d|
    each [ name :: Int | let name = v ++ "One" ]
    each name | let name = v ++ "One" = 1
  |]

one :: [String]
one = expand labels Color

expand defined counter
