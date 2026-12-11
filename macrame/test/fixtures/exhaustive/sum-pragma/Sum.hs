{-# OPTIONS_GHC -Wno-incomplete-patterns #-}

module Sum where

import Macrame

data Shape = Circle Expr | Square Expr

area :: Macro (Shape -> Expr)
macro area (Circle _r) = 1
