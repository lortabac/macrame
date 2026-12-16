{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE CPP #-}

-- A SPECIALISE pragma with an expression (GHC 9.14): the function at
-- its head is a signature name of the where group.
module SpecialiseExpr where

#if __GLASGOW_HASKELL__ >= 914
import Macrame

spec :: Macro (Var -> Decls)
macro spec v = [d|
    v :: Int -> Int
    v n = go n
      where
        go :: Num a => a -> a
        go m = m + 1
        {-# SPECIALISE go @Int #-}
  |]

expand spec next
#endif
