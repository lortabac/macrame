{-# LANGUAGE TemplateHaskell #-}
-- A known gap: the use of t stands before the generated splice, so it
-- is in an earlier group of the segment. GHC typechecks that group, and
-- rejects the stand-in, before the plugin compares the names at the
-- segment's last group.
module GeneratedSpliceUseBefore where

import Language.Haskell.TH
import Macrame

data D = D (expand t Gen) deriving (Show)

withSplice :: Macro Decls
macro withSplice = [d|
    pure [DataD [] (mkName "Gen") [] Nothing [NormalC (mkName "Gen") []] []]
  |]

expand withSplice

t :: Macro (Gen -> Ty)
macro t _x = Int
