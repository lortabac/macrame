{-# LANGUAGE TemplateHaskellQuotes #-}

module Lib (one, defHelper) where

import Macrame

data R = R {helper :: Int}

-- The labels name a field of R, whatever is at top level.
one :: Macro Expr
macro one = case R {helper = 1} of R {} -> 1

defHelper :: Macro Decls
macro defHelper = [d|
    helper :: Int -> Int
    helper x = x
  |]
