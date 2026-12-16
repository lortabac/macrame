{-# LANGUAGE MonadComprehensions #-}

-- Under MonadComprehensions a comprehension is a monad comprehension:
-- still a loop.
module MonadComprehensions where

import Macrame

doubled :: Macro ([Expr] -> Expr)
macro doubled xs = each [ x * 2 | x <- xs ]

a :: [Int]
a = expand doubled [1, 2]
