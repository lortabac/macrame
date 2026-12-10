{-# LANGUAGE RankNTypes #-}

module SignatureForall where

import Macrame (Expr, Macro)

outer :: forall a. Macro (a -> Expr)
macro outer _x = 1

nested :: Macro ((forall a. a) -> Expr)
macro nested _x = 1
