{-# LANGUAGE TemplateHaskellQuotes #-}

-- Equations written by hand in a body count as generated: once the
-- line between them expands to nothing, they are joined.
module BodyEquations where

import Macrame

nothing :: Macro Decls
macro nothing = [d| |]

twoEquations :: Macro (Var -> Decls)
macro twoEquations f = [d|
    f :: Int -> Int
    f 0 = 1
    expand nothing
    f n = n
  |]

expand twoEquations g
