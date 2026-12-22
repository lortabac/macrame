{-# LANGUAGE TemplateHaskell #-}
-- A known limit: GHC renames instance declarations before signatures,
-- so it runs the splice around the stand-in before it reports Exprr,
-- and the stand-in is run.
module SpliceInInstance where

import Language.Haskell.TH
import Macrame

e :: Macro (Expr -> Exprr)
macro e x = x

class C a where c :: a -> Integer

instance C Int where c _ = $(litE (integerL (expand e 2)))
