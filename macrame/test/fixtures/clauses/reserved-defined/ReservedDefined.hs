{-# LANGUAGE PatternSynonyms #-}

module ReservedDefined where

expand :: Int -> Int
expand x = x

macro :: Int

data R = R {macro :: Int, expand :: Int}

class C a where
  expand :: a -> a

foreign import ccall "sin" expand :: Double -> Double

pattern Q :: Int -> Maybe Int
pattern Q {macro} <- Just macro
