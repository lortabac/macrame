{-# LANGUAGE TypeFamilies #-}

module SignatureFamily where

import Macrame (Expr, Macro)

type family F a

data family D a

family :: Macro (F Expr -> Expr)
macro family _x = 1

dataFamily :: Macro (D Expr -> Expr)
macro dataFamily _x = 1
