{-# LANGUAGE TemplateHaskellQuotes #-}

-- The wrapper, as in the fixture wrapper, with one line.
module Lib where

import Macrame

data RecordDesc = Record Con [Field]

asRecord :: Macro (DataDesc -> RecordDesc)
macro asRecord (DataDesc T [RecCon T fields]) = Record T fields

names :: Macro ([Field] -> Expr)
macro names [] = []
macro names ((f :: _) : rest) = n : expand names rest
  where n = show f

count :: Macro ([Field] -> Expr)
macro count [] = 0
macro count (_ : fs) = 1 + expand count fs

fieldNames :: Macro (Var -> RecordDesc -> Decls)
macro fieldNames f (Record _ fs) = [d|
    f :: [String]
    f = expand names fs
  |]

fieldCount :: Macro (Var -> RecordDesc -> Decls)
macro fieldCount f (Record _ fs) = [d|
    f :: Int
    f = expand count fs
  |]

jsonFor :: Macro (Con -> Decls)
macro jsonFor T = [d|
    expand fieldNames namesOf (expand asRecord (expand descOf T))
  |]
  where
    namesOf = uncapitalize T ++ "FieldNames"
