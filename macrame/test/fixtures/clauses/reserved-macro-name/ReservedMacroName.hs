module ReservedMacroName where

macro expand x = x

macro macro = 1

y :: Int
y = expand macro
