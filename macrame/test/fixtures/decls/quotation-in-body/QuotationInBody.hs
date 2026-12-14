{-# LANGUAGE TemplateHaskellQuotes #-}

-- A quotation of declarations inside an expression body is rejected,
-- so a line can't stand in one.
module QuotationInBody where

import Macrame

isFirst :: Macro (Var -> Con -> Decls)
macro isFirst f C = [d| f C = True |]

quoted :: Macro (Var -> Expr)
macro quoted f = id [d|
    expand isFirst f Red
    f _ = False
  |]
