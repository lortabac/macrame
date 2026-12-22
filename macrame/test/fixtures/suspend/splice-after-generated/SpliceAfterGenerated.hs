{-# LANGUAGE TemplateHaskell #-}
-- A stand-in in a top-level splice after a generated splice.
module SpliceAfterGenerated where

import Language.Haskell.TH
import Macrame

withSplice :: Macro Decls
macro withSplice = [d|
    pure [DataD [] (mkName "Gen") [] Nothing [NormalC (mkName "Gen") []] []]
  |]

expand withSplice

m :: Macro (Gen -> Expr)
macro m _x = 1

$(pure (const [] (expand m Gen :: Int)))
