{-# LANGUAGE TemplateHaskell #-}

-- Later is declared after the splice, so Meta, before it, can't see
-- it: the macro is suspended and GHC reports.
module SpliceSegment where

import Macrame (Expr, Macro)

data Meta = Opt Later

$(pure [])

data Later = Later

m :: Macro (Expr -> Expr)
macro m (x :@ Opt) = x
