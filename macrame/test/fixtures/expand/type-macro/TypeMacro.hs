{-# LANGUAGE TemplateHaskellQuotes #-}

-- A type macro. The user's own parentheses around a use stay.
module TypeMacro where

import Macrame (Macro, Ty)

pairOf :: Macro (Ty -> Ty)
macro pairOf t = [t| (t, t) |]

x :: expand pairOf Int
x = (1, 2)

y :: Maybe (expand pairOf Bool)
y = Nothing
