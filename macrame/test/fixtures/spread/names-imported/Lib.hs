{-# LANGUAGE TemplateHaskellQuotes #-}

module Lib where

import Macrame

data P = P

one, two :: Int
one = 1
two = 2

names :: Macro [Var]
macro names = [one, two]

cons :: Macro [Con]
macro cons = [P]

total :: Macro Expr
macro total = [0, spread (expand names)]

totalLambda :: Macro Expr
macro totalLambda = \x -> [x, spread (expand names)]

value :: Macro Expr
macro value = Just (spread (expand cons))

ty :: Macro Ty
macro ty = [t| Maybe (spread (expand cons)) |]
