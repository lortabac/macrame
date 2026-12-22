{-# LANGUAGE TemplateHaskell #-}
-- The same with a [| |] quotation.
module QuotationInSpliceExp where

import Language.Haskell.TH
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

$(do e <- [| \sum -> expand sumOf [1 :: Int, 2] |]
     pure [ValD (VarP (mkName "g")) (NormalB e) []])
