-- asRecord covers records only, on purpose, so the plugin warns that
-- its clauses are incomplete. The other macros here are complete, so
-- the pragma hides nothing else.
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}

-- | General macros that need nothing outside @base@ and @macrame@.
--
-- A module that uses them needs the plugin (@-fplugin=Macrame@) and an
-- import of the macros it names.
module Macrame.Base
  ( -- * Expressions
    apply,

    -- * Records
    fieldNames,
    asRecord,
  )
where

import Macrame
import Macrame.Shapes (RecordDesc (..))

-- | @expand apply f [x1, ..., xn]@ is @f \<*\> x1 \<*\> ... \<*\> xn@.
--
-- With an empty list it is @f@.
apply :: Macro (Expr -> [Expr] -> Expr)

macro apply f [] = f
macro apply f (x : xs) = expand apply (f <*> x) xs

-- | The names of the fields of a record, as a list of strings.
--
-- > expand fieldNames (Record User [userName :: Text, userAge :: Int])
--
-- is @["userName", "userAge"]@.
fieldNames :: Macro (RecordDesc -> Expr)

macro fieldNames (Record _ fields) =
  each [name | (field :: _) <- fields, let name = show field]

-- | A 'RecordDesc' from the description that 'descOf' gives.
--
-- Works only for a type with one record constructor of the same name.
-- Any other type is an error at the use, and so is a type name written
-- qualified (@expand descOf M.User@): the constructor is then @User@.
--
-- > data User = User {userName :: Text, userAge :: Int}
-- > expand fieldNames (expand asRecord (expand descOf User))
--
-- is @["userName", "userAge"]@.
asRecord :: Macro (DataDesc -> RecordDesc)

macro asRecord (DataDesc T [RecCon T fields]) = Record T fields
