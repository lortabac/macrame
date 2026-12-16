{-# LANGUAGE MonadComprehensions #-}

-- A monad comprehension scopes like a list one.
module MonadComprehension where

import Macrame

both :: Macro (Expr -> Expr)
macro both m = [ x + y | x <- m, y <- m ]

d :: Maybe Int -> Maybe Int
d x = expand both x
