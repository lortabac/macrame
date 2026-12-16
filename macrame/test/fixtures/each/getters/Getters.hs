{-# LANGUAGE TemplateHaskellQuotes #-}

-- A getter for each field of a record: a signature loop, then an
-- equation loop whose function is a placeholder of the loop.
module Getters where

import Macrame

data RecordDesc = Record Con [Field]

data FieldMeta = Optional

fieldType :: Macro (Field -> Ty)
macro fieldType (_ :@ Optional :: t) = [t| Maybe t |]
macro fieldType (_ :: t)             = [t| t |]

getters :: Macro (RecordDesc -> Decls)
macro getters (Record ty fields) = [d|
    each [ getField :: ty -> expand fieldType f
         | f@(field :: _) <- fields
         , let getField = "get" ++ capitalize field ]
    each getField r
      | (field :: _) <- fields
      , let getField = "get" ++ capitalize field
      = field r
  |]

user :: Macro RecordDesc
macro user = Record User [userName :: String, userAge :@ Optional :: Int]

data User = User {userName :: String, userAge :: Maybe Int}

expand getters (expand user)
