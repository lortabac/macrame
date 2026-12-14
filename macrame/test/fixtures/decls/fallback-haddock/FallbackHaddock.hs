{-# LANGUAGE TemplateHaskellQuotes #-}

-- A doc comment between a generated equation and the hand-written one
-- is dropped when they are joined, as GHC's parser does.
module FallbackHaddock where

import Macrame

data Color = Red | Green

isFirst :: Macro (Var -> Con -> Decls)
macro isFirst f C = [d| f C = True |]

isRed :: Color -> Bool
expand isFirst isRed Red
-- | Otherwise false.
isRed _ = False
