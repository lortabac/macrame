{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TypeOperators #-}

module Use where

import Macrame (Expr, Macro)
import TA (type (+), type T)

sumOf :: Int + Bool
sumOf = Left 1

t :: Maybe T
t = Nothing

-- Only the type T is imported, not its constructor.
noConstructor :: Macro Expr

macro noConstructor = T
