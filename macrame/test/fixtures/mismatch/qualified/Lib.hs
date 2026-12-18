{-# LANGUAGE TemplateHaskellQuotes #-}

module Lib (qualHelper, defHelper) where

import Macrame

helper :: Int -> Int
helper = (+ 1)

-- A name written qualified is never judged.
qualHelper :: Macro Expr
macro qualHelper = Lib.helper 1

defHelper :: Macro Decls
macro defHelper = [d|
    helper :: Int -> Int
    helper x = x
  |]
