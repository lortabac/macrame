{-# LANGUAGE TypeFamilies #-}

module CA (K (..)) where

class K a where
  type F a
  m :: a -> Int
