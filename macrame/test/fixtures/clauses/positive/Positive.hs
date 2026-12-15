{-# LANGUAGE TemplateHaskellQuotes #-}

module Positive where

import Macrame (Decls, Expr, Macro, Ty, Var)

swap :: Macro ((Expr, Expr) -> Expr)
answer :: Macro Expr
allOf :: Macro ([Expr] -> Expr)
pair :: Macro (Ty -> Ty)
counter :: Macro (Var -> Decls)
nothing :: Macro Decls

macro swap (a, b) = (b, a)
macro answer = 42
macro allOf [] = True
macro allOf (g : gs) = g && expand allOf gs
macro pair a = [t| (a, a) |]
macro counter name = [d|
  name :: Int
  name = start
  |]
  where
    start = "zero"
macro nothing = [d| |]

macro later = 'id

-- | With -haddock, this documents 'later', not a clause.
later :: Macro Expr

a, b :: Macro Expr
macro a = 1
macro b = 2

expandAll :: [Int] -> [Int]
expandAll = map (+ 1)

macros :: Int
macros = length (expandAll [1, 2])
