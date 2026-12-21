{-# LANGUAGE TemplateHaskellQuotes #-}

-- A local inside a quotation captures a name of the body.
module InQuotation where

import Language.Haskell.TH (ExpQ)
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

g :: ExpQ
g = [| \sum -> expand sumOf [1 :: Int, 2] |]
