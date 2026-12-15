{-# LANGUAGE TemplateHaskellQuotes #-}

-- A spread in parentheses where they are not list syntax: one macro per
-- case.
module Parentheses where

import Macrame

list :: Macro ([Expr] -> Expr)
macro list xs = [1, (spread xs)]

listAlone :: Macro ([Expr] -> Expr)
macro listAlone xs = [(spread xs)]

tuple :: Macro ([Expr] -> Expr)
macro tuple xs = (1, (spread xs))

typeList :: Macro ([Ty] -> Ty)
macro typeList tys = [t| Maybe [Int, (spread tys)] |]

tupleType :: Macro ([Ty] -> Ty)
macro tupleType tys = [t| (Int, (spread tys)) |]

deriving' :: Macro ([Ty] -> Decls)
macro deriving' cs = [d|
    data T = T deriving (Show, (spread cs))
  |]

context :: Macro ([Ty] -> Decls)
macro context cs = [d|
    f :: (Show a, (spread cs)) => a -> a
    f = id
  |]

contextTwice :: Macro ([Ty] -> Decls)
macro contextTwice cs = [d|
    f :: ((spread cs)) => a -> a
    f = id
  |]
