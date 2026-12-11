{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}

-- Tags in heads that are not data constructors in scope, or can't be
-- tags.
module UnknownTag where

import Macrame (Expr, Macro)
import Others

data Meta = Optional

pattern P :: Meta
pattern P = Optional

data family DF a

data instance DF Int = DI Expr

m1 :: Macro (Meta -> Expr)
macro m1 Optionl = 1

m2 :: Macro (Expr -> Expr)
macro m2 (x :@ Optionl) = 1

m3 :: Macro (Meta -> Expr)
macro m3 P = 1

m4 :: Macro (Expr -> Expr)
macro m4 (x :@ P) = 1

m5 :: Macro (Two -> Expr)
macro m5 (IP x) = 1

m6 :: Macro (Expr -> Expr)
macro m6 (x :@ IP) = 1

m7 :: Macro (Meta -> Expr)
macro m7 (DI x) = 1

m8 :: Macro (Expr -> Expr)
macro m8 (x :@ DI) = 1
