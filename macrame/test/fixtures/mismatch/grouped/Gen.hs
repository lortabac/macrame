{-# LANGUAGE TemplateHaskellQuotes #-}

-- A record and a function on it, from one use.
module Gen (RecordDesc (..), derive) where

import Macrame

data RecordDesc = Record Con [Field]

record :: Macro (RecordDesc -> Decls)
macro record (Record T fs) = [d| data T = T {spread :: fs} |]

firstField :: Macro (RecordDesc -> Decls)
macro firstField (Record T ((f :: _) : _)) = [d|
    first :: T -> T
    first = f
  |]
macro firstField (Record T []) = [d|
    first :: T -> T
    first x = x
  |]

derive :: Macro (RecordDesc -> Decls)
macro derive d = [d|
    expand record d
    expand firstField d
  |]
