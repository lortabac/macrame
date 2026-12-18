{-# LANGUAGE TemplateHaskellQuotes #-}

module Lib (first, helperCall, defHelper) where

import Macrame

helper :: Int -> Int
helper = (+ 1)

first :: Macro (Expr -> Expr -> Expr)
macro first x _ = x

-- In code: resolved where it is written, at once.
helperCall :: Macro Expr
macro helperCall = case () of () -> helper 1

defHelper :: Macro Decls
macro defHelper = [d|
    helper :: Int -> Int
    helper x = x
  |]
