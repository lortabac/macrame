{-# LANGUAGE TemplateHaskell #-}
-- Two names with one spelling in a splice an expansion generates.
module SameSpellingInGeneratedSpliceCaptured where

import Macrame

-- Only the second length is captured.
second :: Macro (Var -> Expr)
macro second v = (length [()], \v -> length [()])

gen :: Macro (Var -> Decls)
macro gen v = [d|
    pure (const [] (expand second v))
  |]

expand gen length
