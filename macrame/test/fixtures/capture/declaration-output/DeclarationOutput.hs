{-# LANGUAGE TemplateHaskellQuotes #-}

-- A binder the use generates captures a name of the clause.
module DeclarationOutput where

import Macrame

mkF :: Macro (Var -> Decls)
macro mkF v = [d|
    f :: [Int] -> Int
    f v = sum v
  |]

expand mkF sum
