{-# LANGUAGE TemplateHaskell #-}

-- A splice of Gen, and a macro of Gen. GHC gives code to every module
-- this one imports, directly or not, so Lib is used from Plain only.
-- The imports serve only macros: marking them used is a later task.
module Use (a, b) where

import Gen (gen, genPub)

a :: Int
a = $(gen)

b :: Int
b = expand genPub 3
