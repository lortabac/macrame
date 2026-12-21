{-# LANGUAGE TemplateHaskellQuotes #-}

-- A use in the type of SPECIALISE and in the expression of ANN.
module Pragmas where

import Macrame

pair :: Macro (Ty -> Ty)
macro pair t = [t| (t, t) |]

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

total :: (Num a) => (a, a) -> a
total (x, y) = x + y
{-# SPECIALISE total :: expand pair Int -> Int #-}
{-# ANN total (expand swap ("b", "a")) #-}
