{-# LANGUAGE Arrows #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

-- Names inside a splice, a proc and a wildcard construction stay as
-- written in a pattern synonym declaration too, and so do the names after
-- a wildcard pattern. This x is no number, so a wrong lookup is a type
-- error in App. returnA and lift are not needed here.
module Lib where

import Macrame

data C = C Int

data R = R {fx :: Int, fy :: Int}

x :: String
x = "top"

inSplice :: Macro (Con -> Decls)
macro inSplice P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P z = C (z + $(lift ((\x -> x) (1 :: Int))))
  |]

inProc :: Macro (Con -> Decls)
macro inProc P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P z = C ((proc x -> returnA -< x) z)
  |]

construction :: Macro (Con -> Decls)
macro construction P = [d|
    pattern P :: Int -> R
    pattern P z <- R z _ where P fx = let fy = 2 in R {..}
  |]

afterPattern :: Macro (Con -> Decls)
macro afterPattern P = [d|
    pattern P :: R -> C
    pattern P r <- (const (R 0 0) -> r) where
      P r = C ((\R {..} -> fx + length x) r + length x)
  |]
