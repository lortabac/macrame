{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- A variable bound in a pattern synonym declaration is no captured name.
-- It can capture the name of another clause, and a variable of the use
-- can capture a name of the declaration. byLocal, byArgument and mixed
-- are errors. mixed is a false one: nothing captures its last x, but a
-- local of the same use is called x. Renaming it avoids the error.
module PatternSynonym where

import Macrame

data C = C Int

x :: Int
x = 99

getX :: Macro Expr
macro getX = x

parameter :: Macro (Con -> Decls)
macro parameter P = [d|
    pattern P :: Int -> C
    pattern P x <- C x where P x = C (x + 1)
  |]

inside :: Macro (Con -> Decls)
macro inside P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P z = C ((\x -> x) z + (let x = z in x))
  |]

byLocal :: Macro (Con -> Decls)
macro byLocal P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P x = C (expand getX + x)
  |]

byArgument :: Macro (Var -> Con -> Decls)
macro byArgument v P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P z = C ((\v -> x) z)
  |]

mixed :: Macro (Con -> Decls)
macro mixed P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P z = C ((\x -> x) z + x)
  |]

mixedRenamed :: Macro (Con -> Decls)
macro mixedRenamed P = [d|
    pattern P :: Int -> C
    pattern P z <- C z where P z = C ((\y -> y) z + x)
  |]

expand parameter Parameter

expand inside Inside

expand byLocal ByLocal

expand byArgument x ByArgument

expand mixed Mixed

expand mixedRenamed MixedRenamed
