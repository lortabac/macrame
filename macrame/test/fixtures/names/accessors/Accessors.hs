{-# LANGUAGE TemplateHaskellQuotes #-}

-- Built names at a type, a binder, a signature and a field label.
module Accessors where

import Macrame

accessors :: Macro (Var -> Var -> Decls)
macro accessors name field = [d|
    getField :: Name -> Int
    getField = field
    setField :: Int -> Name -> Name
    setField v r = r { field = v }
  |]
  where
    Name     = capitalize name
    getField = "get" ++ capitalize field
    setField = "set" ++ capitalize field

data User = User {size :: Int}

expand accessors user size

bump :: User -> User
bump u = setSize (getSize u + 1) u
