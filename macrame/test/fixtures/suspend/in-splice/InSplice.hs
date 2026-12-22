{-# LANGUAGE TemplateHaskell #-}
-- A held use inside a splice: a nested splice in the signature's own
-- group is not run once the renamer has reported, and GHC stops at that
-- group before the top-level splice.
module InSplice where

import Language.Haskell.TH
import Macrame

e :: Macro (Expr -> Exprr)
macro e x = x

mk :: Int -> Q [Dec]
mk _ = pure []

y0 = $(litE (integerL (expand e 2)))

$(mk (expand e 1))

y = $(litE (integerL (expand e 2)))
