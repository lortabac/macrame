{-# LANGUAGE LambdaCase #-}

-- The clause rules don't apply in module code: arguments read as code,
-- with each and Each as ordinary names, are copied unchanged.
module Outside where

import Macrame

data Box = Each Int

direct :: Macro (Expr -> Expr)
macro direct x = x

a :: Box -> Int
a = expand direct (\case Each n | n > 0 -> n; _ -> 0)

b :: Int
b = expand direct (let each x = x + 1 in each 1)
