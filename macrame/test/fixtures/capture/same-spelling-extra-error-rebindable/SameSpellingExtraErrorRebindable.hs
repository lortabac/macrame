{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE TemplateHaskell #-}

-- An extra error that stays: nothing captures the fromInteger of the
-- clause. But the one of the literal 1 is the local, and in a top-level
-- splice GHC doesn't say where it comes from.
module SameSpellingExtraErrorRebindable where

import Macrame
import Prelude

literal :: Macro (Var -> Expr)
macro literal v = (\v -> 1, fromInteger 2 :: Int)

-- Outside of a splice there is no error.
outside :: ((Integer -> Int) -> Int, Int)
outside = expand literal fromInteger

$(const (pure []) (expand literal fromInteger :: ((Integer -> Int) -> Int, Int)))
