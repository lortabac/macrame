{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
-- asRecord takes only a type with one record constructor.
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}

-- A record with the fields of another, read with descOf.
module RecordFromDescription where

import Macrame

data User = User {name :: String, age :: Int}

data RecordDesc = Record Con [Field]

asRecord :: Macro (DataDesc -> RecordDesc)
macro asRecord (DataDesc T [RecCon _ fields]) = Record T fields

mirror :: Macro (Con -> RecordDesc -> Decls)
macro mirror M (Record _ fields) = [d|
    data M = M {spread :: fields}
  |]

expand mirror Mirror (expand asRecord (expand descOf User))
