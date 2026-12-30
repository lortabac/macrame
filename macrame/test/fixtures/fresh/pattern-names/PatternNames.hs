{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE RequiredTypeArguments #-}

-- The names a Spread in a pattern binds.
module PatternNames where

import Macrame

data N = N

data I = I Int

data P = P Int Bool

data R = R Int Bool Char Int

data W = W {a :: Int}

-- The list's names are numbered after the binders of the body.
counter :: Macro ([Ty] -> Expr)
macro counter tys = \b -> case b of R a (Spread xs) _ -> a
  where xs = freshLocals tys

useCounter :: R -> Int
useCounter = expand counter [Bool, Char]

-- The binder of an inner macro is numbered after the list's names.
inner :: Macro (Expr -> Expr)
macro inner e = \c -> (e, c)

nested :: Macro ([Ty] -> Expr)
macro nested tys = \b (P (Spread xs)) -> expand inner b
  where xs = freshLocals tys

useNested :: Char -> P -> Int -> (Char, Int)
useNested = expand nested [Int, Bool]

-- As many names as elements.
constructor :: Macro (Con -> [Ty] -> Expr)
macro constructor C tys = \(C (Spread xs)) -> 1
  where xs = freshLocals tys

none :: N -> Int
none = expand constructor N []

one :: I -> Int
one = expand constructor I [Int]

three :: (Int, Bool, Char) -> Int
three = expand constructor (,,) [Int, Bool, Char]

-- The numbers start again at each use.
twice :: (P -> Int, P -> Int)
twice = (expand constructor P [Int, Bool], expand constructor P [Int, Bool])

-- The wildcard keeps the name of a, not of the list.
wildcard :: Macro (Expr -> [Ty] -> Expr)
macro wildcard v tys = case v of R a (Spread xs) _ -> W {..}
  where xs = freshLocals tys

useWildcard :: R -> W
useWildcard r = expand wildcard r [Bool, Char]

-- So does a type variable spelled like it.
typeVariable :: Macro (Expr -> [Ty] -> Expr)
macro typeVariable v tys = case v of
  R a (Spread xs) _ -> let f :: forall a. a -> a; f y = y in f a
  where xs = freshLocals tys

useTypeVariable :: R -> Int
useTypeVariable r = expand typeVariable r [Bool, Char]
