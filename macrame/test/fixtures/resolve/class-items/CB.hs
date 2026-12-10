{-# LANGUAGE TypeFamilies #-}

module CB (L (..)) where

class L a where
  type G a
  n :: a -> Int
