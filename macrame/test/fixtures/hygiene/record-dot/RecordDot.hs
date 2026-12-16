{-# LANGUAGE OverloadedRecordDot #-}

-- A field after a dot is text: the binder of the same spelling is
-- renamed, the field is not.
module RecordDot where

import Macrame

data T = T {a :: Int}

plusA :: Macro (Expr -> Expr)
macro plusA r = (\a -> a + r.a) 1

f :: T -> Int
f t = expand plusA t
