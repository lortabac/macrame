{-# LANGUAGE Arrows #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Nothing captures the last x or total of each body, though a local
-- variable of the same use has that name. No errors.
module SameSpelling where

import Control.Arrow (returnA)
import Lib
import Macrame

data C = C Int

x :: Int
x = 99

total :: Int
total = 99

getX :: Macro Expr
macro getX = x

mixed :: Macro (Con -> Decls)
macro mixed P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P z = C ((\x -> x) z + x)
  |]

equations :: Macro (Con -> Decls)
macro equations P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where
      P 0 = C 0
      P x | x > 9 = C x
      P _ = C x
  |]

otherLine :: Macro (Con -> Var -> Decls)
macro otherLine P f = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P x = C x
    f :: Int
    f = x
  |]

nested :: Macro (Con -> Var -> Decls)
macro nested P f = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P x = C x
    f :: Int
    f = expand getX
  |]

arrow :: Macro (Expr -> Expr)
macro arrow z = (\x -> (proc y -> returnA -< y) x) z + x

arrowVariable :: Macro (Expr -> Expr)
macro arrowVariable z = (proc x -> returnA -< x) z + x

-- A built name, and a name of another module's clause that is not in
-- scope there: they mean the local in every module.
built :: Macro (Var -> Expr)
macro built v = (\v -> b + 1, total)
  where b = "total"

foreign' :: Macro (Var -> Expr)
macro foreign' v = (\v -> expand plusTotal 1, total)

expand mixed Mixed

expand equations Equations

expand otherLine OtherLine line

expand nested Nested nest

a1, a2 :: Int
a1 = expand arrow 1
a2 = expand arrowVariable 1

b1, b2 :: (Int -> Int, Int)
b1 = expand built total
b2 = expand foreign' total
