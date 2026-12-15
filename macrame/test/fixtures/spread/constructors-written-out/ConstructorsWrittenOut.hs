{-# LANGUAGE TemplateHaskellQuotes #-}

-- Constructors written out in the clause. No signature names Constr.
module ConstructorsWrittenOut where

import Macrame

made :: Macro (Con -> Decls)
macro made T = [d|
    data T = Spread [PosCon A [], RecCon B [x :: Int]]
  |]

expand made T
