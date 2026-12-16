{-# LANGUAGE Arrows #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

-- proc, a quasi-quote and a splice use names the plugin can't see: the
-- binders in scope where they are written keep their names.
module Opaque where

import Language.Haskell.TH (mkName, varE, varP)
import Macrame
import Quoter (var)

-- f is the arrow, used from inside proc.
arrow :: Macro (Expr -> Expr)
macro arrow g = (\f -> proc y -> f -< y) g

-- The quoter turns its text into the variable name.
quoted :: Macro (Expr -> Expr)
macro quoted x = (\name -> [var|name|]) x

-- The splice binds x again: the body's x is that one.
splicedPattern :: Macro (Expr -> Expr)
macro splicedPattern a = (\x -> (\ $(varP (mkName "x")) -> x) x) a

-- The splice names x.
spliced :: Macro (Expr -> Expr)
macro spliced a = (\x -> $(varE (mkName "x"))) a

one :: Int -> Int
one = expand arrow (+ 1)

two :: Int
two = expand quoted 2

three :: Int
three = expand splicedPattern 3

four :: Int
four = expand spliced 4
