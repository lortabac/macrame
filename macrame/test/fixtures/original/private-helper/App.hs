-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- App has a helper of its own: the bodies still mean Lib's.
module App (a, b, c, helper) where

import Lib (check, unbox, wrap)

helper :: Int -> Int
helper = negate

a :: Int
a = expand check 1

b :: expand wrap -> Int
b _ = 2

c :: Int
c = expand unbox 3
