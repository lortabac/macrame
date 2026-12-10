{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}

-- Local definitions of every kind, used plain and as Local.x.
module Local where

import Macrame (Expr, Macro)

-- The field is only in the second constructor, and the type and the
-- constructors have different names: GHC names the field after MkT.
data T = MkT Int | MkU {f :: Int}

type Syn = T

type family TF a

type instance TF Int = T

data family DF a

data instance DF Int = DI1 | DI2 {h :: Int}

pattern PS :: Int -> T
pattern PS {pf} = MkT pf

class K a where
  type AT a
  m :: a -> Int

instance K Int where
  type AT Int = Bool
  m = id

px, py :: Int
(px, py) = (1, 2)

foreign import ccall "sin" c_sin :: Double -> Double

x :: Int
x = 1

answer :: Macro Expr

macro answer = (Local.x, MkT, Local.MkU, Local.answer)

values :: [Int]
values =
  [ x,
    Local.x,
    px,
    Local.py,
    fieldOf (MkU 1),
    case DI2 1 of
      DI2 {Local.h = n} -> n
      DI1 -> 0,
    Local.pf (PS 2),
    Local.m (0 :: Int),
    round (Local.c_sin 1)
  ]

types :: (Syn, Local.TF Int, DF Int, Local.AT Int, T) -> Local.T
types (_, t, _, _, _) = t

fieldOf :: T -> Int
fieldOf t = case t of
  MkU {Local.f = n} -> n
  MkT n -> n

constrained :: (K a, Local.K a) => a -> Int
constrained = m

patterns :: T -> Int
patterns t = case t of
  PS n -> n
  Local.MkU {Local.f = n} -> n
  _ -> case DI1 of
    Local.DI1 -> 0
    _ -> 1
