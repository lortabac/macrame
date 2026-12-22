{-# LANGUAGE TemplateHaskell #-}
-- A signature names a type that a splice defines, and an expansion
-- generates the splice. GHC's groups don't match the plugin's segments
-- there, so the name is compared at the segment's last group.
module GeneratedSplice where

import Language.Haskell.TH
import Macrame

withSplice :: Macro Decls
macro withSplice = [d|
    pure [DataD [] (mkName "Gen") [] Nothing [NormalC (mkName "Gen") []] []]
  |]

expand withSplice

m :: Macro (Gen -> Expr)
macro m _x = 1

x :: Int
x = expand m Gen
