{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Names a body binds locally are never looked up, even when Lib has
-- a top-level name of that spelling.
module Lib
  ( R (..),
    withLet,
    underWildcard,
    punned,
    ident,
    getter,
    bumped,
    x,
    y,
    v,
    getFoo,
  )
where

import Macrame

data R = R {fieldA :: Int}

x, y, v :: Bool
x = True
y = True
v = True

getFoo :: Bool
getFoo = True

-- x is a let binder: not Lib's x.
withLet :: Macro (Expr -> Expr)
macro withLet e = let x = e in x + 1

-- y is kept, not renamed, under the wildcard: still not Lib's y.
underWildcard :: Macro (Expr -> Expr)
macro underWildcard e = let y = e in case R 1 of R {..} -> y + fieldA

-- The pun's variable is the local fieldA; only the label resolves.
punned :: Macro (Expr -> Expr)
macro punned e = let fieldA = e in R {fieldA}

-- a is a type variable, v a local: neither is looked up.
ident :: Macro Decls
macro ident = [d|
    identity :: a -> a
    identity v = v
  |]

-- getN is a placeholder: built at the use, not looked up.
getter :: Macro (Var -> Decls)
macro getter n = [d|
    getN :: Int
    getN = 1
  |]
  where
    getN = "get" ++ capitalize n

-- x is a loop variable: not Lib's x.
bumped :: Macro ([Expr] -> Expr)
macro bumped xs = each [x + 1 | x <- xs]
