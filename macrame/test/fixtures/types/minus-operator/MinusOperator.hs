{-# LANGUAGE TemplateHaskellQuotes #-}

-- GHC reads this as the operator - applied to (expand k), so the use
-- has no argument.
module MinusOperator where

import Macrame

k :: Macro (Expr -> Ty)

macro k _ = [t| Int |]

y :: expand k -1
y = 0
