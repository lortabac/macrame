{-# LANGUAGE TemplateHaskell #-}
-- Like generated-splice, but GHC's typechecker would reject the
-- stand-in. The name is compared at the segment's last group, before
-- that group is typechecked, so the plugin's error comes first.
module GeneratedSpliceTypecheck where

import Language.Haskell.TH
import Macrame

withSplice :: Macro Decls
macro withSplice = [d|
    pure [DataD [] (mkName "Gen") [] Nothing [NormalC (mkName "Gen") []] []]
  |]

expand withSplice

m :: Macro (Gen -> Expr)
macro m _x = 1

x :: String
x = show (expand m Gen)
