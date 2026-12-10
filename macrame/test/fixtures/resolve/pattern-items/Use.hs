{-# LANGUAGE PatternSynonyms #-}

module Use where

import PA (T (..), pattern C, pattern P)

unP :: T -> Int
unP (P n) = n
unP (MkT n) = n

mk :: T
mk = MkT 1

u :: Bool
u = case C of
  C -> True
