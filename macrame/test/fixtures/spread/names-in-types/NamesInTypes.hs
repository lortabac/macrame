{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spreads of names in a type: arguments, positional fields, tuple
-- parts, list elements. A lowercase name is a type variable.
module NamesInTypes where

import Macrame

data T x y z = T x y z

data Proxy (a :: k) = Proxy

vars :: Macro (Var -> [Var] -> Ty)
macro vars a vs = [t| T a (spread vs) |]

varsTuple :: Macro ([Var] -> Ty)
macro varsTuple vs = [t| (Int, spread vs) |]

varsList :: Macro ([Var] -> Ty)
macro varsList vs = [t| Proxy [Int, spread vs] |]

varsTicked :: Macro ([Var] -> Ty)
macro varsTicked vs = [t| Proxy '[Int, spread vs] |]

varsDecls :: Macro (Con -> Var -> Var -> Var -> [Var] -> Decls)
macro varsDecls P f a b vs = [d|
    data P a b = P Int (spread vs)
    f :: T a (spread vs) -> (Int, spread vs) -> Proxy [Int, spread vs] -> Proxy '[Int, spread vs]
    f _ _ _ = Proxy
  |]

cons :: Macro (Var -> [Con] -> Ty)
macro cons a cs = [t| T a (spread cs) |]

consTuple :: Macro ([Con] -> Ty)
macro consTuple cs = [t| (Int, spread cs) |]

consList :: Macro ([Con] -> Ty)
macro consList cs = [t| Proxy [Int, spread cs] |]

consTicked :: Macro ([Con] -> Ty)
macro consTicked cs = [t| Proxy '[Int, spread cs] |]

consDecls :: Macro (Con -> Var -> Var -> [Con] -> Decls)
macro consDecls P f a cs = [d|
    data P = P Int (spread cs)
    f :: T a (spread cs) -> (Int, spread cs) -> Proxy [Int, spread cs] -> Proxy '[Int, spread cs]
    f _ _ _ = Proxy
  |]

v1 :: b -> c -> expand vars a [b, c] -> b
v1 _ _ (T _ b _) = b

v2 :: b -> expand varsTuple [b]
v2 b = (1, b)

v3 :: b -> expand varsList [b]
v3 _ = Proxy

v4 :: b -> expand varsTicked [b]
v4 _ = Proxy

expand varsDecls P v5 a b [b, a]

c1 :: a -> expand cons a [Bool, Char]
c1 a = T a True 'c'

c2 :: expand consTuple [Bool]
c2 = (1, True)

c3 :: expand consList [Bool]
c3 = Proxy

c4 :: expand consTicked [Bool]
c4 = Proxy

expand consDecls Q c5 a [Bool, Char]
