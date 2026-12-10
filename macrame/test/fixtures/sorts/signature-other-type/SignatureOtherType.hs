{-# LANGUAGE DataKinds #-}

module SignatureOtherType where

import Data.Kind (Type)
import Macrame (Expr, Macro)

swap :: Macro ((Expr :: Type) -> Expr)
macro swap _x = 1

literal :: Macro ("text" -> Expr)
macro literal _x = 1

promotedList :: Macro ('[Expr] -> Expr)
macro promotedList _x = 1

applied :: Macro (a Expr -> Expr)
macro applied _x = 1
