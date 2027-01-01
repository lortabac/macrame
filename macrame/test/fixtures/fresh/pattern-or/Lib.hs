{-# LANGUAGE OrPatterns #-}

-- A Spread inside an or-pattern, which can't bind variables. With an
-- empty list it compiles. GHC has or-patterns from 9.12.
module Lib where

import Macrame

data T = A | B | C Int

either_ :: Macro (Con -> [Ty] -> Expr)
macro either_ K tys = \v -> case v of
    (K (Spread xs); B) -> True
    _ -> False
  where xs = freshLocals tys

noNames :: T -> Bool
noNames = expand either_ A []
