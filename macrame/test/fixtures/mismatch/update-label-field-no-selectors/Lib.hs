{-# LANGUAGE TemplateHaskellQuotes #-}

module Lib (R, bumped, defHelper, defField) where

import Macrame

data R = R {helper :: Int}

-- The update label can only be a field.
bumped :: Macro Expr
macro bumped = let r = R {helper = 1} in r {helper = 2}

defHelper :: Macro Decls
macro defHelper = [d|
    helper :: Int -> Int
    helper x = x
  |]

defField :: Macro Decls
macro defField = [d| data S = S {helper :: Int} |]
