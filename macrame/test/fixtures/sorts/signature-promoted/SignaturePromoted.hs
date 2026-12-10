{-# LANGUAGE DataKinds #-}

module SignaturePromoted where

import Macrame (Con, Expr, Field, Macro)

data RecordDesc = Record Con [Field]

user :: Macro (Record -> Expr)
macro user _x = 1
