{-# LANGUAGE TemplateHaskell #-}
-- The same with a typed quotation.
module QuotationInSpliceTyped where

import Language.Haskell.TH
import Language.Haskell.TH.Syntax (unTypeCode)
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

$(do e <- unTypeCode [|| (\sum -> expand sumOf [1 :: Int, 2]) length :: Int ||]
     pure [ValD (VarP (mkName "g")) (NormalB e) []])
