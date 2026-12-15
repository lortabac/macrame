{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spreads in a context, with and without parentheses.
module Context where

import Macrame

several :: Macro (Var -> [Ty] -> Decls)
macro several f cs = [d|
    f :: (Show a, spread cs) => a -> String
    f = show
  |]

parenthesised :: Macro (Var -> [Ty] -> Decls)
macro parenthesised f cs = [d|
    f :: (spread cs) => a -> a
    f = id
  |]

bare :: Macro (Var -> [Ty] -> Decls)
macro bare f cs = [d|
    f :: spread cs => a -> a
    f = id
  |]

quoted :: Macro ([Ty] -> Ty)
macro quoted cs = [t| forall a. (Show a, spread cs) => a -> String |]

expand several f1 [type (Eq a)]

expand several f2 []

expand parenthesised f3 [type (Show a)]

expand bare f4 [type (Show a), type (Eq a)]

expand bare f5 []

f6 :: expand quoted [Ord a]
f6 = show
