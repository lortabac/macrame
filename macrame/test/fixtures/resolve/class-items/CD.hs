{-# LANGUAGE TypeFamilies #-}

module CD (N (..)) where

class N a where
  type H a
