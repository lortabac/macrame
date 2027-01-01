{-# LANGUAGE Arrows #-}

-- A fresh name that gets inside arrow notation as an Expr is not checked.
module SpreadHidden where

import Macrame

data P = P Int Int

inProc :: Macro ([Expr] -> Expr)
macro inProc es = proc y -> id -< [y, spread es]

throughMacro :: Macro ([Ty] -> Expr)
macro throughMacro tys = \(P (Spread xs)) -> expand inProc [spread xs]
  where xs = freshLocals tys

useThroughMacro :: P -> Int -> [Int]
useThroughMacro = expand throughMacro [Int, Int]

throughLoop :: Macro ([Ty] -> Expr)
macro throughLoop tys = \(P (Spread xs)) ->
  each [ proc y -> id -< [x, y] | x <- [spread xs] ]
  where xs = freshLocals tys

useThroughLoop :: P -> [Int -> [Int]]
useThroughLoop = expand throughLoop [Int, Int]
