{-# LANGUAGE TemplateHaskellQuotes #-}

-- GHC's parser rejects this, so the plugin is never called.
module FractionalLiteral where

import Macrame

k :: Macro (Expr -> Ty)

macro k _ = [t| Int |]

y :: expand k 2.5
y = 0
