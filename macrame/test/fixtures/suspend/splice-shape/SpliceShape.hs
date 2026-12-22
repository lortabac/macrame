{-# LANGUAGE TemplateHaskell #-}
-- A tag whose shape has a misspelled field, used in a splice of an instance.
module SpliceShape where

import Language.Haskell.TH
import Macrame

data Meta = Opt Feild

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

class C a where c :: a -> (Integer, Integer)
instance C Int where c _ = $(litE (integerL (fst (expand swap (1 :@ Opt, 2)))))
