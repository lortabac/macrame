{-# LANGUAGE PatternSynonyms #-}

module PA (pattern P, T (..), U (..)) where

data T = MkT Int

data U = C

pattern P :: Int -> T
pattern P n = MkT n
