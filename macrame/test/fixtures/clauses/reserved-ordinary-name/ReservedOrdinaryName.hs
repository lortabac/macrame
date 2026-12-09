{-# LANGUAGE NamedFieldPuns, QuasiQuotes #-}

module ReservedOrdinaryName (f, macro) where

f :: Int
f = macro

g :: macro -> Int
g _ = 1

data C = C {field :: Int}

h :: C
h = C {macro}

q :: Int
q = [macro|hi|]
