{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE RecordWildCards #-}
-- Many kinds of syntax in a top-level splice: the walk does not crash.
module SpliceWalk where

import Control.Monad (when)
import Data.Functor.Identity (Identity (..))
import Data.List (sortOn)
import Language.Haskell.TH
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

$(do
    let r = Identity {runIdentity = [2, 3 :: Int]}
        r2 = r {runIdentity = [4 :: Int]}
        k Identity {..} = length runIdentity
        n = if k r2 > 2 then show (k r) else "x"
    xs <- mapM (\x -> pure (x + 1)) (sortOn negate [1 :: Int, 2])
    when (null xs) (fail n)
    [d| y :: Int; y = $(litE (integerL (toInteger (expand sumOf xs)))) |])
