-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Desc (nameRec, labelRec) where

import Gen
import Macrame (Macro)

nameRec :: Macro RecordDesc
macro nameRec = Record NameRec [name :: String]

labelRec :: Macro RecordDesc
macro labelRec = Record LabelRec [label :: String]
