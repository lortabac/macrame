{-# LANGUAGE TemplateHaskellQuotes #-}

-- Two inserts are in scope here. Nothing is reported here; a use where
-- insert lands as a reference is an error.
module Lib (add, addTo) where

import Data.Map (insert)
import Data.Set (insert)
import Macrame

add :: Macro (Expr -> Expr -> Expr)
macro add k s = insert k s

addTo :: Macro (Expr -> Expr)
macro addTo s = \k -> insert k s
