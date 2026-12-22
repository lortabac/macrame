{-# LANGUAGE TemplateHaskell #-}
-- P is declared after a splice that holds a use of B's macro.
module SpliceBootA (P (..), f, z) where

import SpliceBootB (pair)
import Macrame (Expr)
import Language.Haskell.TH (integerL, litE)

z :: Integer
z = $(litE (integerL (expand pair (P 3 4))))

pure []

data P = P Feild Expr

f :: Int
f = 1
