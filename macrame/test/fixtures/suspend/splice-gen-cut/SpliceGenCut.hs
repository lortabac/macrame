{-# LANGUAGE TemplateHaskell #-}
-- Like splice-gen-between, with a misspelt name in the splice's group.
module SpliceGenCut where

import Language.Haskell.TH
import Macrame

e :: Macro (Expr -> Exprr)
macro e x = x

class C a where c :: a -> Integer

instance C Int where c _ = $(litE (integerL (expand m Gen)))

withSplice :: Macro Decls
macro withSplice = [d|
    pure [DataD [] (mkName "Gen") [] Nothing [NormalC (mkName "Gen") []] []]
  |]

expand withSplice

m :: Macro (Gen -> Expr)
macro m _x = 1
