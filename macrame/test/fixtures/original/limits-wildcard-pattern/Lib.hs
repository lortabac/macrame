{-# LANGUAGE RecordWildCards #-}

-- After a wildcard pattern every name is left as written: any of them
-- may be a field the pattern binds. So the private helper is not
-- looked up.
module Lib (R (..), total) where

import Macrame (Expr, Macro)

helper :: Int -> Int
helper = (+ 1)

data R = R {fa :: Int}

total :: Macro (Expr -> Expr)
macro total r = case r of R {..} -> helper fa
