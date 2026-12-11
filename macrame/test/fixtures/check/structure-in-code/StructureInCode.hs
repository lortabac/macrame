-- A use of a macro that gives a structure, where code is needed.
module StructureInCode where

import Macrame

data RecordDesc = Record Con [Field]

user :: Macro RecordDesc
macro user = Record T []

x = expand user
