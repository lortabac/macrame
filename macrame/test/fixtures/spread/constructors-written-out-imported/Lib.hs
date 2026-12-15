{-# LANGUAGE TemplateHaskellQuotes #-}

-- Constructors written out in a clause, used in another module.
module Lib (made) where

import Macrame

made :: Macro (Con -> Decls)
macro made T = [d|
    data T = Spread [PosCon A [], RecCon B [x :: Int]]
  |]
