{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Four consumers of a record description, their helpers, the derive
-- shorthand, and a wrapper that reads an existing type with descOf.
-- asRecord covers records only, so it gets IncompleteMacroClauses:
-- the warning is off in this module.
module Examples.Json.Consumers
  ( record,
    deriveToJSON,
    deriveFromJSON,
    fieldNames,
    derive,
    asRecord,
    jsonFor,
  )
where

import Examples.Json.Shapes (FieldMeta (..), RecordDesc (..))
import Examples.Json.Value
import Macrame

record :: Macro (RecordDesc -> Decls)
macro record (Record T fields) = [d|
    data T = T { spread :: expand recordFields fields }
      deriving (Show, Eq)
  |]

recordFields :: Macro ([Field] -> [Field])
macro recordFields fields =
  each [ field :: expand fieldType f | f@(field :: _) <- fields ]

fieldType :: Macro (Field -> Ty)
macro fieldType (_ :@ Optional :: t) = [t| Maybe t |]
macro fieldType (_ :: t)             = [t| t |]

deriveToJSON :: Macro (RecordDesc -> Decls)
macro deriveToJSON (Record T fields) = [d|
    instance ToJSON T where
      toJSON v = object (each [ expand jsonKey T field .= field v | (field :: _) <- fields ])
  |]

deriveFromJSON :: Macro (RecordDesc -> Decls)
macro deriveFromJSON (Record T fields) = [d|
    instance FromJSON T where
      parseJSON = withObject label (\o ->
        expand apply (pure T) (each [ expand parseField T o f | f <- fields ]))
  |]
  where
    label = show T

apply :: Macro (Expr -> [Expr] -> Expr)
macro apply f []       = f
macro apply f (x : xs) = expand apply (f <*> x) xs

parseField :: Macro (Con -> Expr -> Field -> Expr)
macro parseField ty o (field :@ Optional :: _) = o .:? expand jsonKey ty field
macro parseField ty o (field :: _)             = o .: expand jsonKey ty field

jsonKey :: Macro (Con -> Var -> Str)
macro jsonKey ty field = key
  where key = show (uncapitalize (dropPrefix (uncapitalize ty) field))

fieldNames :: Macro (RecordDesc -> Expr)
macro fieldNames (Record _ fields) =
  each [ name | (field :: _) <- fields, let name = show field ]

derive :: Macro (Macro RecordDesc -> [Macro (RecordDesc -> Decls)] -> Decls)
macro derive _ []       = [d| |]
macro derive d (k : ks) = [d|
    expand k (expand d)
    expand derive d ks
  |]

asRecord :: Macro (DataDesc -> RecordDesc)
macro asRecord (DataDesc T [RecCon T fields]) = Record T fields

jsonFor :: Macro (Con -> Decls)
macro jsonFor T = [d|
    expand deriveToJSON (expand asRecord (expand descOf T))
    expand deriveFromJSON (expand asRecord (expand descOf T))
  |]
