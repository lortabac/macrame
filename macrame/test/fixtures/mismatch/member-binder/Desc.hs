module Desc (nameRec, labelRec) where

import Gen
import Macrame (Macro)

nameRec :: Macro RecordDesc
macro nameRec = Record NameRec [name :: String]

labelRec :: Macro RecordDesc
macro labelRec = Record LabelRec [label :: String]
