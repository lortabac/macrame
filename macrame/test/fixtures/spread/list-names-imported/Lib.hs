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

list :: Macro ([Expr] -> Expr)
macro list xs = [spread xs]

function :: Macro ([Ty] -> Ty)
macro function [] = [t| Int |]
macro function (t : ts) = [t| t -> expand function ts |]

exprs :: Macro [Expr]
macro exprs = [spread (expand names)]

viaArgument :: Macro Expr
macro viaArgument = expand list [spread (expand names)]

viaGenerator :: Macro Expr
macro viaGenerator = each [ y | y <- [spread (expand names)] ]

viaBody :: Macro Expr
macro viaBody = expand list (expand exprs)

value :: Macro Expr
macro value = expand list [spread (expand cons)]

ty :: Macro Ty
macro ty = expand function [spread (expand cons)]
