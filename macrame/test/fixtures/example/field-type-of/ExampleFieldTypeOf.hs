{-# LANGUAGE ExplicitNamespaces #-}

-- A description used as an argument, from a type: the type of one
-- field, found by name.
module ExampleFieldTypeOf where

import Macrame

data RecordDesc = Record Con [Field]

user :: Macro RecordDesc
macro user = Record User [userName :: String, userAge :: Int]

fieldTypeOf :: Macro (RecordDesc -> Var -> Ty)
macro fieldTypeOf (Record _ fields) f = expand typeIn fields f

-- The type of the field named by the second argument. A repeated
-- variable is a test.
typeIn :: Macro ([Field] -> Var -> Ty)
macro typeIn ((_f :: t) : _) _f = t
macro typeIn (_ : fs) f = expand typeIn fs f
macro typeIn [] _ = type ()

x :: expand fieldTypeOf (expand user) userAge
x = 3
