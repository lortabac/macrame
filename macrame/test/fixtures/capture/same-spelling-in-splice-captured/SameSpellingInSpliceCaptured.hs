{-# LANGUAGE TemplateHaskell #-}
-- Two names with one spelling in a top-level splice, one captured.
module SameSpellingInSpliceCaptured where

import Lib
import Macrame

-- Only the second length is captured.
second :: Macro (Var -> Expr)
macro second v = (length [()], \v -> length [()])

-- The second maxBound goes through a macro of another module.
through :: Macro (Var -> Expr)
macro through v = (maxBound :: Int, \v -> expand plusOne maxBound)

pure (const [] (expand second length, expand through maxBound))
