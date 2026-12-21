{-# LANGUAGE TemplateHaskellQuotes #-}

-- A record from a description, and a function on its type.
module Gen (RecordDesc (..), record, firstField, fieldFn) where

import Macrame

data RecordDesc = Record Con [Field]

record :: Macro (RecordDesc -> Decls)
macro record (Record T fs) = [d| data T = T {spread :: fs} |]

-- The first field as a function, or the identity.
firstField :: Macro (RecordDesc -> Decls)
macro firstField (Record T ((f :: _) : _)) = [d|
    first :: T -> T
    first = f
  |]
macro firstField (Record T []) = [d|
    first :: T -> T
    first x = x
  |]

-- The first field, or the identity.
fieldFn :: Macro (RecordDesc -> Expr)
macro fieldFn (Record _ ((f :: _) : _)) = f
macro fieldFn (Record _ []) = \x -> x
