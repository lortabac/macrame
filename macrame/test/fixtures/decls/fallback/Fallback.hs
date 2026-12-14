{-# LANGUAGE TemplateHaskellQuotes #-}

-- A generated equation is joined with the hand-written one after it.
module Fallback where

import Macrame

data Color = Red | Green

isFirst :: Macro (Var -> Con -> Decls)
macro isFirst f C = [d| f C = True |]

isRed :: Color -> Bool
expand isFirst isRed Red
isRed _ = False
