{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}

-- Forms that need names in scope at the use.
module Lib (wild, dotted, R, r0) where

import Macrame (Expr, Macro)

data R = R {fa :: Int}

r0 :: R
r0 = R {fa = 0}

-- A construction with a wildcard fills its fields at the use.
wild :: Macro Expr
macro wild = let fa = 1 in R {..}

-- A field through HasField needs the field in scope at the use.
dotted :: Macro (Expr -> Expr)
macro dotted r = r.fa
