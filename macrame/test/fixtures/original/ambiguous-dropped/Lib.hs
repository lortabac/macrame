{-# LANGUAGE TemplateHaskellQuotes #-}

-- Two inserts are in scope here, but every insert goes to an argument
-- a clause drops: no error at the use.
module Lib (keepFirst, dropped) where

import Data.Map (insert)
import Data.Set (insert)
import Macrame

keepFirst :: Macro (Expr -> Expr -> Expr)
macro keepFirst a _ = a

-- Both inserts go to an argument keepFirst drops: as a name, and in
-- code.
dropped :: Macro (Expr -> Expr)
macro dropped x = expand keepFirst (expand keepFirst x (insert x)) (\y -> insert y)
