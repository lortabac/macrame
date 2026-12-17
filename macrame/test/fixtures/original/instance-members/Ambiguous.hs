{-# LANGUAGE TemplateHaskellQuotes #-}

-- toList is ambiguous as a plain name here, but an instance binder is
-- looked up among the members of its class, as GHC does.
module Ambiguous (listy, size) where

import Data.Foldable (toList)
import GHC.IsList (IsList (..))
import Macrame (Con, Decls, Macro)

size :: Maybe Int -> Int
size = length . Data.Foldable.toList

listy :: Macro (Con -> Decls)
macro listy T = [d|
    instance IsList T where
      type Item T = Int
      fromList _ = T
      toList _ = []
  |]
