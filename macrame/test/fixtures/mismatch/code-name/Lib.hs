{-# LANGUAGE TemplateHaskellQuotes #-}

module Lib (codeHelper, defHelper) where

import Macrame

helper :: Int -> Int
helper = (+ 1)

-- helper is in code here.
codeHelper :: Macro Expr
macro codeHelper = case () of () -> helper 1

defHelper :: Macro Decls
macro defHelper = [d|
    helper :: Int -> Int
    helper x = x
  |]
