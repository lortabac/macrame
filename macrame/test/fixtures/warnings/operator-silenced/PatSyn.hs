{-# LANGUAGE PatternSynonyms #-}

-- Defines (:@) as a pattern synonym.
module PatSyn (pattern (:@)) where

pattern (:@) :: Int -> Int -> (Int, Int)
pattern a :@ b = (a, b)
