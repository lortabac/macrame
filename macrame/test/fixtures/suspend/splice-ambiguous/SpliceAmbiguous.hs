{-# LANGUAGE TemplateHaskell #-}
-- An ambiguous name, with the use in a splice of an instance.
module SpliceAmbiguous where

import SpliceAmbiguousLib
import Language.Haskell.TH
import Macrame

data Thing = MkThing

m :: Macro (Thing -> Expr)
macro m _ = 1

class C a where c :: a -> Integer
instance C Int where c _ = $(litE (integerL (expand m MkThing)))
