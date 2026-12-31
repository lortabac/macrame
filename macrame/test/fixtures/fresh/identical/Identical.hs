-- A fresh name is identical only to itself: a repeated head variable.
module Identical where

import Macrame

data P = P Int Int

same :: Macro (Expr -> Expr -> Expr)
macro same e e = "same"
macro same _ _ = "different"

sameLists :: Macro ([Expr] -> [Expr] -> Expr)
macro sameLists es es = "same"
macro sameLists _ _ = "different"

-- Every pair of names of one list.
pairs :: Macro ([Ty] -> Expr)
macro pairs tys = \(P (Spread xs)) ->
  (spread xs, each [ (expand same x y) | x <- xs, y <- xs ])
  where xs = freshLocals tys

usePairs :: P -> (Int, Int, [String])
usePairs = expand pairs [Int, Int]

lists :: Macro ([Ty] -> Expr)
macro lists tys = \(P (Spread xs)) (P (Spread ys)) ->
  ( [spread xs, spread ys],
    expand sameLists [spread xs] [spread xs],
    expand sameLists [spread xs] [spread ys],
    each [ expand same x y | x <- xs, y <- ys ],
    expand sameLists [spread xs] (each [ x | x <- xs ])
  )
  where
    xs = freshLocals tys
    ys = freshLocals tys

useLists :: P -> P -> ([Int], String, String, [String], String)
useLists = expand lists [Int, Int]
