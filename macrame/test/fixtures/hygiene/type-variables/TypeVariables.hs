{-# LANGUAGE ScopedTypeVariables #-}

-- Type variables are not renamed. A term binder whose spelling is not
-- a type variable of its scope is.
module TypeVariables where

import Macrame

annotated :: Macro (Expr -> Expr)
macro annotated e = (\(x :: [a]) -> (reverse x :: [a])) e

a :: [Int] -> [Int]
a x = expand annotated x
