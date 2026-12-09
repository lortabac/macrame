module MalformedHead where

macro Swap x = x

y :: Int
y = 1

macro _ x = x

z :: Int
z = 1

macro = 1

a :: Int
a = 1

x `macro` w = 1

b :: Int
b = 1

macro (+) x = x

c :: Int
c = 1

macro (f) x = x

d :: Int
d = 1

macro (expand) x = x
