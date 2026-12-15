{-# LANGUAGE TemplateHaskellQuotes #-}

-- A use in a field type is expanded in the declaration, and again for
-- each descOf that reads it.
module FieldUse where

import Macrame

-- The type of the first field of the first constructor.
firstFieldType :: Macro (DataDesc -> Ty)
macro firstFieldType (DataDesc _ (PosCon _ (t : _) : _)) = [t| t |]
macro firstFieldType (DataDesc _ (RecCon _ ((_ :: t) : _) : _)) = [t| t |]

pair :: Macro (Ty -> Ty)
macro pair t = [t| (t, t) |]

data T = T (expand pair Int)

one :: expand firstFieldType (expand descOf T)
one = (1, 2)

two :: expand firstFieldType (expand descOf T)
two = (3, 4)
