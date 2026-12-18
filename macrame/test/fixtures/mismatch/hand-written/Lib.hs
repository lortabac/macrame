module Lib (callHelper) where

import Macrame

helper :: Int -> Int
helper = (+ 1)

callHelper :: Macro Expr
macro callHelper = helper 1
