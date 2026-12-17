{-# LANGUAGE TemplateHaskellQuotes #-}

-- The class of the instance is not in scope here: a use generates it.
-- So its method binder m is left as written, not taken for Lib's m.
module Lib (named, instanceOf, m) where

import Macrame (Con, Decls, Macro)

-- Not the method.
m :: Bool
m = True

named :: Macro Decls
macro named = [d|
    class Named a where
      m :: a -> Int
  |]

instanceOf :: Macro (Con -> Decls)
macro instanceOf T = [d|
    instance Named T where
      m _ = 1
  |]
