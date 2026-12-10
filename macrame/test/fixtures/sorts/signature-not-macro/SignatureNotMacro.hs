{-# LANGUAGE DataKinds #-}

module SignatureNotMacro where

import Macrame (Con, Expr, Field)

data RecordDesc = Record Con [Field]

answer :: Expr
macro answer = 42

list :: [Expr]
macro list = []

int :: Int
macro int = 1

user :: Record
macro user = 1
