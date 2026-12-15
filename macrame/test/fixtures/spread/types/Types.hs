{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spreads of types: arguments, fields, tuple parts, list elements.
module Types where

import Macrame

data T x y z = T x y z

applied :: Macro ([Ty] -> Ty)
macro applied tys = [t| T Int (spread tys) |]

signature :: Macro ([Ty] -> Decls)
macro signature tys = [d|
    s :: T Int (spread tys)
    s = T 1 True 'c'
  |]

either' :: Macro ([Ty] -> Ty)
macro either' tys = [t| Either (spread tys) |]

fields :: Macro (Con -> [Ty] -> Decls)
macro fields P tys = [d|
    data P = P Int (spread tys)
  |]

single :: Macro (Con -> [Ty] -> Decls)
macro single P tys = [d|
    data P = P (spread tys)
  |]

withOther :: Macro (Con -> Con -> [Ty] -> Decls)
macro withOther P Q tys = [d|
    data P = P (spread tys) | Q
  |]

wrapped :: Macro ([Ty] -> Decls)
macro wrapped tys = [d|
    newtype N = N (spread tys)
  |]

tuple :: Macro ([Ty] -> Ty)
macro tuple tys = [t| (Int, spread tys) |]

none :: Macro ([Ty] -> Ty)
macro none tys = [t| (spread tys, spread tys) |]

list :: Macro ([Ty] -> Ty)
macro list tys = [t| Proxy [Int, spread tys] |]

listAlone :: Macro ([Ty] -> Ty)
macro listAlone tys = [t| Proxy [spread tys] |]

listSig :: Macro ([Ty] -> Decls)
macro listSig tys = [d|
    p :: Proxy [Int, spread tys]
    p = Proxy
  |]

tupleSig :: Macro (Var -> [Ty] -> Decls)
macro tupleSig f tys = [d|
    f :: (Int, spread tys)
    f = undefined
  |]

ticked :: Macro ([Ty] -> Ty)
macro ticked tys = [t| Proxy '[Int, spread tys] |]

tickedAlone :: Macro ([Ty] -> Ty)
macro tickedAlone tys = [t| Proxy '[spread tys] |]

data Proxy (a :: k) = Proxy

t1 :: expand applied [Bool, Char]
t1 = T 1 True 'c'

expand signature [Bool, Char]

t2 :: expand either' [Int, Bool]
t2 = Left 1

t3 :: (expand either' []) Int Bool
t3 = Right True

expand fields P0 []

expand fields P2 [Bool, Char]

expand single S0 []

expand single S1 [Int]

expand single S2 [Int, Bool]

expand withOther W Other [Int]

expand wrapped [Int]

t4 :: expand tuple [Bool]
t4 = (1, True)

t5 :: expand tuple []
t5 = 1

t6 :: expand none []
t6 = ()

t7 :: expand list [Bool]
t7 = Proxy

t8 :: expand list []
t8 = Proxy

t9 :: expand listAlone [Bool]
t9 = Proxy

t10 :: expand listAlone [Bool, Char]
t10 = Proxy

t11 :: expand listAlone []
t11 = Proxy

expand listSig [Bool]

expand tupleSig u1 [Bool]

expand tupleSig u0 []

t12 :: expand ticked []
t12 = Proxy

t13 :: expand ticked [Bool]
t13 = Proxy

t14 :: expand ticked [Bool, Char]
t14 = Proxy

t15 :: expand tickedAlone []
t15 = Proxy
