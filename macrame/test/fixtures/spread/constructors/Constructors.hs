{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spreads of constructors.
module Constructors where

import Macrame

withFixed :: Macro (Con -> [Constr] -> Decls)
macro withFixed T cons = [d|
    data T = A | Spread cons
  |]

twice :: Macro (Con -> [Constr] -> [Constr] -> Decls)
macro twice T xs ys = [d|
    data T = Spread xs | Middle | Spread ys
  |]

only :: Macro (Con -> [Constr] -> Decls)
macro only T cons = [d|
    data T = Spread cons
  |]

nullary :: Macro ([Con] -> [Constr])
macro nullary [] = []
macro nullary (c : cs) = PosCon c [] : expand nullary cs

enum :: Macro (Con -> [Con] -> Decls)
macro enum T cs = [d|
    data T = Spread (expand nullary cs)
      deriving (Show, Eq)
  |]

expand withFixed T1 [PosCon B [Int, type (Maybe Bool)], RecCon C [c :: Char]]

expand twice T2 [PosCon X []] [PosCon Y [Int]]

expand only Empty []

expand enum Color [Red, Green, Blue]
