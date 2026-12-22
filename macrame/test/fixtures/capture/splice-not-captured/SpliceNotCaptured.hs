{-# LANGUAGE TemplateHaskell #-}
-- A local of the same name inside an argument, out of reach of the
-- clause's name: no error.
module SpliceNotCaptured where

import Macrame

ap :: Macro (Expr -> Expr)
macro ap f = f (sum [1 :: Int])

pure (const [] (expand ap (\sum -> sum)))
