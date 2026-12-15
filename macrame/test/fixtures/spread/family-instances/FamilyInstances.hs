{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeFamilies #-}

-- Spreads in the arguments of a type or data family instance head.
module FamilyInstances where

import Macrame

type family F a b c

data family D a b

type family G a b where
  G Int Int = Bool

class C a where
  type A a b c

instances :: Macro ([Ty] -> Decls)
macro instances tys = [d|
    type instance F Int (spread tys) = Bool
    data instance D (spread tys) = D1 | D2
    instance C Int where
      type A Int (spread tys) = Char
  |]

closed :: Macro ([Ty] -> Decls)
macro closed tys = [d|
    type family H a b where
      H (spread tys) = Int
  |]

expand instances [Char, Bool]

expand closed [Int, Bool]
