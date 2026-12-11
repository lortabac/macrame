{-# LANGUAGE TemplateHaskell #-}

-- The tag resolves where the signature is: before the splice, where
-- Opt is not in scope yet.
module SpliceSegmentSignature where

import Macrame (Expr, Macro)

m :: Macro (Expr -> Expr)
macro m (x :@ Opt) = x

$(pure [])

data Meta = Opt
