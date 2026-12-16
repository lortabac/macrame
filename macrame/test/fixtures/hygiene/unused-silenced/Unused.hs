{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Local binders that the body never uses. A name that starts with _
-- is never reported, and neither is a binder that keeps its name.
-- With -Wno-unused-matches and -Wno-unused-local-binds: nothing.
module Unused where

import Macrame

data P = P {px :: Int}

lambda :: Macro (Expr -> Expr)
macro lambda x = (\y -> x) ()

letBound :: Macro (Expr -> Expr)
macro letBound x = let y = () in x

underscore :: Macro (Expr -> Expr)
macro underscore x = (\_y -> let _z = () in x) ()

withWhere :: Macro (Var -> Decls)
macro withWhere v = [d|
    v :: Int -> Int
    v n = 1
      where
        unusedHere = ()
  |]

a :: Int
a = expand lambda 1

b :: Int
b = expand letBound 2

c :: Int
c = expand underscore 3

expand withWhere one

-- px keeps its name: the wildcard uses it, unseen.
kept :: Macro (Expr -> Expr)
macro kept x = (\px -> P {..}) x

d :: P
d = expand kept 4
