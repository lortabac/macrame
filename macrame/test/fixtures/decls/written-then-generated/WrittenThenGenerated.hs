{-# LANGUAGE TemplateHaskellQuotes #-}

-- A hand-written equation, then a generated one: they are joined.
module WrittenThenGenerated where

import Macrame

data Color = Red | Green

isFirst :: Macro (Var -> Con -> Decls)
macro isFirst f C = [d| f C = True |]

isRed :: Color -> Bool
isRed Green = False
expand isFirst isRed Red
