{-# LANGUAGE TemplateHaskellQuotes #-}

-- Two inserts are in scope here, but insert lands only as a binder:
-- no error at the use.
module Lib (mk) where

import Data.Map (insert)
import Data.Set (insert)
import Macrame

-- insert lands only as a binder.
mk :: Macro Decls
macro mk = [d|
    expand define insert
  |]

define :: Macro (Var -> Decls)
macro define f = [d|
    f :: Int
    f = 1
  |]
