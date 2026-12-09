module MalformedExpandType where

a :: expand -> Int
a _ = 1

b :: Maybe expand
b = Nothing

c :: Int `expand` Int
c = 1

d :: expand (Maybe Int)
d = 1
