{-# LANGUAGE RecordWildCards #-}

-- A record wildcard binds names the plugin can't see: the binders in
-- scope where it is written keep their names. A binder inside an
-- expand written under it is still renamed.
module Wildcard where

import Macrame

data T = T {a :: Int, b :: Int}

helper :: Macro (Expr -> Expr)
macro helper e = e + 1

applyOne :: Macro (Expr -> Expr)
macro applyOne f = f 1

-- The wildcard pattern binds a and b.
sumT :: Macro (Expr -> Expr)
macro sumT r = (\T {..} -> a + b) r

-- The wildcard construction uses the let's a and b: they keep their
-- names.
build :: Macro (Expr -> Expr)
macro build x = let a = x; b = x in T {..}

-- a, bound by the wildcard, is passed to another macro.
inHole :: Macro (Expr -> Expr)
macro inHole r = (\T {..} -> expand helper a) r

-- b keeps its name; z, inside the expand, is renamed.
underWildcard :: Macro (Expr -> Expr)
macro underWildcard x = let b = x in T {a = expand applyOne (\z -> z), ..}

one :: T -> Int
one t = expand sumT t

two :: Int -> T
two n = expand build n

three :: T -> Int
three t = expand inHole t

four :: Int -> T
four x = expand underWildcard x
