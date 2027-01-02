{-# LANGUAGE TemplateHaskell #-}
-- Two names with one spelling in a quotation in a top-level splice.
module SameSpellingInQuotationCaptured where

import Macrame

-- Only the second length is captured.
second :: Macro (Var -> Expr)
macro second v = (length [()], \v -> length [()])

$(do _ <- [| expand second length |]
     pure [])
