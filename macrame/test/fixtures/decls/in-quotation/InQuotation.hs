{-# LANGUAGE TemplateHaskellQuotes #-}

-- A line in a quotation of declarations in ordinary code.
module InQuotation where

import Language.Haskell.TH (Dec, Q)
import Macrame

counter :: Macro (Con -> Var -> Decls)
macro counter N inc = [d|
    newtype N = N Int
    inc :: N -> N
    inc (N n) = N (n + 1)
  |]

q :: Q [Dec]
q = [d|
    expand counter Foo incFoo
  |]
