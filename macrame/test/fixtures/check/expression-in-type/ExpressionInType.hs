{-# LANGUAGE TemplateHaskellQuotes #-}

-- An expression parameter given something that is only a type.
module ExpressionInType where

import Macrame

k :: Macro (Expr -> Ty)
macro k _e = [t| Int |]

x :: expand k (Maybe Int)
x = 1
