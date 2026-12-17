-- A consumer of a description: the names it gets stay as written, so
-- they mean the user's.
module Lib (firstField, userName) where

import Macrame

-- Not the user's.
userName :: Int
userName = 0

firstField :: Macro (DataDesc -> Expr)
macro firstField (DataDesc _ [RecCon _ ((f :: _) : _)]) = f
macro firstField _ = error "no field"
