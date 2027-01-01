{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE ViewPatterns #-}

-- Variables bound in a pattern synonym declaration are local, even if
-- spelled x or words. Outside their scope, x and words are still looked
-- up here. Neither is a number, so a wrong lookup is a type error in
-- App.
module Lib
  ( C (..),
    R (..),
    parameters,
    infixForm,
    implicit,
    fields,
    equations,
    viewPattern,
    lambda,
    letGroup,
    whereGroup,
    alternative,
    statements,
    comprehension,
    puns,
    wildcard,
    inExpand,
    asVar,
    inLoop,
    mixed,
  )
where

import Macrame

data C = C Int

data R = R {fx :: Int, fy :: Int}

x, size :: String
x = "top"
size = "top"

plusX :: Macro (Expr -> Expr)
macro plusX e = e + length x

ident :: Macro (Expr -> Expr)
macro ident e = e

lam :: Macro (Var -> Expr -> Expr)
macro lam v e = \v -> e

parameters :: Macro (Con -> Con -> Decls)
macro parameters P Q = [d|
    pattern P :: Int -> C
    pattern P x <- C x where P x = C x
    pattern Q :: Int -> C
    pattern Q words <- C words where Q words = C words
  |]

infixForm :: Macro (Con -> Decls)
macro infixForm P = [d|
    pattern P :: Int -> Int -> (Int, Int)
    pattern x `P` words = (x, words)
  |]

implicit :: Macro (Con -> Decls)
macro implicit P = [d|
    pattern P :: Int -> C
    pattern P x = C x
  |]

-- The fields are also top-level names of the result.
fields :: Macro (Con -> Decls)
macro fields P = [d|
    pattern P :: Int -> Int -> (Int, Int)
    pattern P {size, other} <- (size, other) where P size words = (size, words)
    {-# COMPLETE P #-}
    swap :: (Int, Int) -> (Int, Int)
    swap p = p {size = other p, other = size p}
  |]

-- The x of the first equation is the one of this module.
equations :: Macro (Con -> Decls)
macro equations P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where
      P 0 = C (length x)
      P x = C x
  |]

viewPattern :: Macro (Con -> Decls)
macro viewPattern P = [d|
    pattern P :: Int -> C
    pattern P z <- C ((\x -> x + 1) -> z)
  |]

lambda :: Macro (Con -> Con -> Decls)
macro lambda P Q = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P z = C ((\x -> x) z)
    pattern Q :: Int -> C
    pattern Q z <- C z where Q z = C ((\words -> words) z)
  |]

letGroup :: Macro (Con -> Decls)
macro letGroup P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P z = C (let { x = z; words y = y + x } in words x)
  |]

whereGroup :: Macro (Con -> Decls)
macro whereGroup P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where
      P z | x > 0 = C x
          | otherwise = C z
        where x = z
  |]

alternative :: Macro (Con -> Decls)
macro alternative P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where
      P z = case z of
        0 -> C 0
        x | even x, words <- x -> C (words + x)
          | otherwise -> C x
  |]

statements :: Macro (Con -> Decls)
macro statements P = [d|
    pattern P :: Int -> [Int]
    pattern P z <- [z] where P z = do { x <- [z]; let { words = x }; [words] }
  |]

comprehension :: Macro (Con -> Decls)
macro comprehension P = [d|
    pattern P :: Int -> [Int]
    pattern P z <- [z] where P z = [x | x <- [z]]
  |]

puns :: Macro (Con -> Con -> Decls)
macro puns P Q = [d|
    pattern P :: Int -> R
    pattern P fx <- R {fx} where P fx = R {fx, fy = 0}
    pattern Q :: R -> C
    pattern Q r <- (const (R 0 0) -> r) where Q R {fx} = C fx
  |]

-- After a wildcard any name may be one of its fields.
wildcard :: Macro (Con -> Decls)
macro wildcard P = [d|
    pattern P :: R -> C
    pattern P r <- (const (R 0 0) -> r) where P R {..} = C (fx + fy)
  |]

-- The argument is the local x. The x of plusX is the one of this module.
inExpand :: Macro (Con -> Decls)
macro inExpand P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P x = C (expand plusX x + (expand ident (\y -> y + x)) 1)
  |]

-- These variables keep their names, so they can be passed as a Var.
asVar :: Macro (Con -> Decls)
macro asVar P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P x = C ((expand lam x x) 7 + x)
  |]

inLoop :: Macro (Con -> [Expr] -> Decls)
macro inLoop P es = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P z = C (sum (each [(\x -> x + e) z + length x | e <- es]))
  |]

-- Local names, and the names of this module and of the Prelude outside
-- their scope.
mixed :: Macro (Con -> Con -> Decls)
macro mixed P Q = [d|
    pattern P :: Int -> C
    pattern P x <- C x where P z = C ((\x -> x) z + length x)
    pattern Q :: Int -> C
    pattern Q z <- C (subtract (length x) -> z) where
      Q z = C ((let words = z in words) + length (words "a b"))
  |]
