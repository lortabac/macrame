{-# LANGUAGE TemplateHaskell #-}

-- A line in a quotation under a top-level splice is the quotation's:
-- no warning for the use above it, and a plain UnknownType below it.
module TopSplice where

import Desc (item)
import Gen
import Macrame

outline :: Macro (DataDesc -> Expr)
macro outline (DataDesc _ _) = ()

firstFn :: Int -> Int
firstFn = expand fieldFn (expand item)

$( [d| expand record (expand item) |] )

items :: ()
items = expand outline (expand descOf Item)
