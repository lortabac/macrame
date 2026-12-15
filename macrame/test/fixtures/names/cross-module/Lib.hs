{-# LANGUAGE TemplateHaskellQuotes #-}

-- Macros with name bindings, used from another module.
module Lib (counter, labelled, getter) where

import Macrame

counter :: Macro (Var -> Decls)
macro counter name = [d|
    newtype Name = Name Int deriving Show
    incName :: Name -> Name
    incName (Name n) = Name (n + 1)
  |]
  where
    Name    = capitalize name
    incName = "inc" ++ capitalize name

labelled :: Macro (Var -> Expr)
macro labelled field = (label, field)
  where label = show (dropPrefix "user" field)

getter :: Macro (Var -> Var)
macro getter field = getField
  where getField = "get" ++ capitalize field
