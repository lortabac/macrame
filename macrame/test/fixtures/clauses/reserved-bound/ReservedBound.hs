{-# LANGUAGE NamedFieldPuns, PatternSynonyms #-}
{-# LANGUAGE ExplicitNamespaces, RequiredTypeArguments, TypeAbstractions #-}

module ReservedBound where

import Macrame (Expr, Macro)

f :: Int -> Int
f expand = 1

g :: Int -> Int
g = \macro -> 1

h :: Int
h = 1
  where
    macro x = x

i :: Int
i = let expand = 1 in 2

j :: (forall expand. Int) -> Int
j _ = 1

m :: Macro (Expr -> Expr)
macro m expand = 1

pattern P expand <- Just expand

{-# RULES "r" forall expand. id 1 = 1 #-}

data C = C {field :: Int}

k :: C -> Int
k C {macro} = 1

l :: Maybe Int -> Int
l expand@(Just _) = 1

n :: forall a. a -> a
n @expand x = x

o :: forall a. a -> a
o @macro x = x

p :: forall a -> Int
p (type expand) = 1
