{-# LANGUAGE TemplateHaskellQuotes #-}

-- GHC's parser rejects this, so the plugin is never called.
module NegativeLiteral where

import Macrame

k :: Macro (Expr -> Ty)

macro k _ = [t| Int |]

y :: expand k (-1)
y = 0
