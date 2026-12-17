-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# LANGUAGE RecordWildCards #-}

-- RecordWildCards: the body's wildcard pattern is compiled here.
module App (a, b, c, identity, getFoo, d) where

import Lib (R (..), bumped, getter, ident, punned, underWildcard, withLet)

a :: Int
a = expand withLet 1

b :: Int
b = expand underWildcard 2

c :: R
c = expand punned 3

expand ident

expand getter foo

d :: [Int]
d = expand bumped [1, 2]
