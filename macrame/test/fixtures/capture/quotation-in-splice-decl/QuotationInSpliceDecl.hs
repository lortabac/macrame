{-# LANGUAGE TemplateHaskell #-}
-- A local inside a [d| |] quotation in a top-level splice captures a
-- name of the body.
module QuotationInSpliceDecl where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

$([d| f :: ([Int] -> Int) -> Int
      f sum = expand sumOf [1, 2] |])
