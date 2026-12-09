{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE NamedFieldPuns #-}

module MalformedExpandExpression where

a = expand

b xs = map expand xs

c = 1 `expand` 2

d = (`expand` 1)

e = expand (f)

g = expand 1

h = expand @Int f

data C = C {field :: Int}

i = C {expand}

expand 1
