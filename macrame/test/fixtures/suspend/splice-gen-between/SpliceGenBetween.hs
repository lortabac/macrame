{-# LANGUAGE TemplateHaskell #-}
-- A known limit: the splice runs in a group before the generated splice
-- that defines Gen, so at that point GHC has not seen Gen.
module SpliceGenBetween where

import Language.Haskell.TH
import Macrame

class C a where c :: a -> Integer

instance C Int where c _ = $(litE (integerL (expand m Gen)))

withSplice :: Macro Decls
macro withSplice = [d|
    pure [DataD [] (mkName "Gen") [] Nothing [NormalC (mkName "Gen") []] []]
  |]

expand withSplice

m :: Macro (Gen -> Expr)
macro m _x = 1
