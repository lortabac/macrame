{-# LANGUAGE TemplateHaskellQuotes #-}

-- The use defines a helper of its own; Lib.helper still means Lib's.
module Lib (mk) where

import Macrame (Decls, Macro)

helper :: Bool
helper = True

mk :: Macro Decls
macro mk = [d|
    helper :: Int
    helper = 2

    check :: Bool
    check = Lib.helper
  |]
