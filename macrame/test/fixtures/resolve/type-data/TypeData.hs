{-# LANGUAGE TypeData #-}

-- The constructors of a type data declaration are types.
module TypeData where

import Data.Kind (Type)
import Macrame (Expr, Macro)

type data K = K1 | K2

type P :: K -> Type
data P k = P

p1 :: P K1
p1 = P

p2 :: P TypeData.K2
p2 = P

noValue :: Macro Expr

macro noValue = (K1, TypeData.K2)
