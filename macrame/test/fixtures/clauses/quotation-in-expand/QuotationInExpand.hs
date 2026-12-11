{-# LANGUAGE TemplateHaskellQuotes #-}

module QuotationInExpand where

import Macrame (Expr, Macro)

inClause :: Macro Expr
macro inClause = expand f [| 1 |]

inCode :: Int
inCode = expand f [| 2 |]

nameQuote :: Int
nameQuote = expand f 'g

f :: Macro (Expr -> Expr)
macro f x = x
