{-# LANGUAGE TemplateHaskell #-}
-- GHC renames instance declarations before signatures, so it would run
-- the splice around the stand-in before it reports Exprr. The plugin
-- reports Exprr first, with GHC's message.
module SpliceInInstance where

import Language.Haskell.TH
import Macrame

e :: Macro (Expr -> Exprr)
macro e x = x

class C a where c :: a -> Integer

instance C Int where c _ = $(litE (integerL (expand e 2)))
