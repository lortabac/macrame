{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spreads of expressions: arguments, list elements, tuple parts, in a
-- part and in opaque code.
module Expressions where

import Macrame

g :: Int -> Int -> Int -> Int
g a b c = a + b + c

args :: Macro ([Expr] -> Expr)
macro args xs = g 1 (spread xs)

lambda :: Macro ([Expr] -> Expr)
macro lambda xs = \x -> g x (spread xs)

decl :: Macro ([Expr] -> Decls)
macro decl xs = [d|
    y :: Int
    y = g 1 (spread xs)
  |]

elements :: Macro ([Expr] -> Expr)
macro elements xs = [1, spread xs, 2]

pair :: Macro ([Expr] -> Expr)
macro pair xs = (True, spread xs)

unit :: Macro ([Expr] -> Expr)
macro unit xs = (spread xs, spread xs)

alone :: Macro ([Expr] -> Expr)
macro alone xs = negate (spread xs)

annotated :: Macro ([Expr] -> Expr)
macro annotated xs = (g 1 (spread xs) :: Int)

comprehension :: Macro ([Expr] -> Expr)
macro comprehension xs = [g x (spread xs) | x <- [1, 2 :: Int]]

annotatedType :: Macro ([Ty] -> Expr)
macro annotatedType tys = (undefined :: Either (spread tys))

wrapTy :: Macro (Ty -> Expr)
macro wrapTy t = (undefined :: t)

typeForm :: Macro ([Ty] -> Expr)
macro typeForm tys = expand wrapTy (type (Either (spread tys)))

lambdaList :: Macro ([Expr] -> Expr)
macro lambdaList xs = \x -> [x, spread xs]

lambdaTuple :: Macro ([Expr] -> Expr)
macro lambdaTuple xs = \x -> (x, spread xs)

a1 :: Int
a1 = expand args [2, 3]

a2 :: Int -> Int
a2 = expand lambda [2, 3]

expand decl [2, 3]

a3 :: [Int]
a3 = expand elements [3, 4]

a4 :: Bool
a4 = expand pair []

a5 :: (Bool, Int)
a5 = expand pair [1]

a6 :: ()
a6 = expand unit []

a7 :: Int -> Int
a7 = expand alone []

a8 :: Int
a8 = expand annotated [2, 3]

a9 :: [Int]
a9 = expand comprehension [2, 3]

a10 :: Int -> [Int]
a10 = expand lambdaList [1, 2]

a11 :: Int -> Int
a11 = expand lambdaTuple []

a12 :: Either Int Bool
a12 = expand annotatedType [Int, Bool]

a13 :: Either Int Bool
a13 = expand typeForm [Int, Bool]
