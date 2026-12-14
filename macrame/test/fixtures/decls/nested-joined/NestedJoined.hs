{-# LANGUAGE TemplateHaskellQuotes #-}

-- Two nested uses generate equations of one function: they are
-- joined, with the hand-written one after the use.
module NestedJoined where

import Macrame

data Color = Red | Green | Blue

isC :: Macro (Var -> Con -> Decls)
macro isC f C = [d| f C = True |]

both :: Macro (Var -> Con -> Con -> Decls)
macro both f A B = [d|
    expand isC f A
    expand isC f B
  |]

isWarm :: Color -> Bool
expand both isWarm Red Green
isWarm _ = False
