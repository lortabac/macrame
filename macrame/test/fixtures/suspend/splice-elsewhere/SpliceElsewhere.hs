{-# LANGUAGE TemplateHaskell #-}
-- A stand-in elsewhere does not stop other splices; GHC reports the name.
module SpliceElsewhere where

import Language.Haskell.TH
import Macrame

e :: Macro (Expr -> Exprr)
macro e x = x

class C a where c :: a -> Integer
instance C Int where c _ = $(litE (integerL 2))

y :: Integer
y = expand e 2
