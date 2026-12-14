{-# LANGUAGE TemplateHaskell #-}

-- A body with a splice line: GHC cuts a group at the use. The use of
-- swap above it names a stub defined below it.
module GeneratedSplice where

import Macrame

withSplice :: Macro (Con -> Decls)
macro withSplice N = [d|
    data N = N
    pure []
  |]

x :: (Int, Int)
x = expand swap (1, 2)

expand withSplice T

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)
