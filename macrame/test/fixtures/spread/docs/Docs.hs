{-# LANGUAGE TemplateHaskellQuotes #-}

-- Doc comments on spreads are dropped: no copy carries one.
module Docs where

import Macrame

positional :: Macro (Con -> [Ty] -> Decls)
macro positional T tys = [d|
    data T = T Int (spread tys) -- ^ The fields.
  |]

record :: Macro (Con -> [Field] -> Decls)
macro record T fields = [d|
    data T = T
      { -- | The fields.
        spread :: fields
      }
  |]

constructors :: Macro (Con -> [Constr] -> Decls)
macro constructors T cons = [d|
    data T
      = -- | The constructors.
        Spread cons
  |]

expand positional A [Bool, Char]

expand record B [x :: Int, y :: Int]

expand constructors C [PosCon C1 [Int], PosCon C2 []]
