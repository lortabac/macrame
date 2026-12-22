{-# LANGUAGE TemplateHaskell #-}
-- A type stand-in inside a splice in an instance.
module SpliceTypeStandIn where

import Language.Haskell.TH
import Macrame

t :: Macro (Tyy -> Ty)
macro t x = x

class C a where c :: a -> Integer
instance C Int where c _ = $(litE (integerL (const 2 (undefined :: expand t Int))))
