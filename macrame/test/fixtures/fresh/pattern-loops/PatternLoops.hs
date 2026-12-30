{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spread in a pattern that a loop repeats.
module PatternLoops where

import Macrame

data P = P Int Bool

data T = T0 | T1 Int | T2 Bool Char

data Pos = Pos Con [Ty]

-- The list is made in the loop's let: each copy has its own names.
perCopy :: Macro ([Pos] -> Decls)
macro perCopy cons = [d|
    fields :: T -> Int
    each fields (C (Spread xs)) | Pos C tys <- cons, let xs = freshLocals tys = 1
  |]

expand perCopy [Pos T0 [], Pos T1 [Int], Pos T2 [Bool, Char]]

alternatives :: Macro ([Pos] -> Expr)
macro alternatives cons = \t -> case t of
  Each C (Spread xs) | Pos C tys <- cons, let xs = freshLocals tys -> 1

useAlternatives :: T -> Int
useAlternatives = expand alternatives [Pos T0 [], Pos T1 [Int], Pos T2 [Bool, Char]]

-- The list is made in the where part: all the copies have the same
-- names.
shared :: Macro ([Ty] -> [Expr] -> Expr)
macro shared tys ns = each [ \(P (Spread xs)) -> n | n <- ns ]
  where xs = freshLocals tys

useShared :: [P -> Int]
useShared = expand shared [Int, Bool] [1, 2]

-- Two loops, each with its list: one Spread per list.
sideBySide :: Macro ([Pos] -> Expr)
macro sideBySide cons =
  ( each [ \(C (Spread xs)) -> 1 | Pos C tys <- cons, let xs = freshLocals tys ],
    each [ \(C (Spread xs)) -> 2 | Pos C tys <- cons, let xs = freshLocals tys ]
  )

useSideBySide :: ([P -> Int], [P -> Int])
useSideBySide = expand sideBySide [Pos P [Int, Bool], Pos P [Int, Bool]]

-- One Spread, in an inner loop: names per copy of the outer loop.
nested :: Macro ([Pos] -> [Expr] -> Expr)
macro nested cons ns =
  each
    [ each [ \(C (Spread xs)) -> n | n <- ns ]
    | Pos C tys <- cons, let xs = freshLocals tys
    ]

useNested :: [[P -> Int]]
useNested = expand nested [Pos P [Int, Bool], Pos P [Int, Bool]] [1, 2]

-- In the list of a later generator.
laterGenerator :: Macro ([Pos] -> Expr)
macro laterGenerator cons =
  each
    [ y
    | Pos C tys <- cons, let xs = freshLocals tys, y <- [\(C (Spread xs)) -> 1]
    ]

useLaterGenerator :: [P -> Int]
useLaterGenerator = expand laterGenerator [Pos P [Int, Bool], Pos P [Int, Bool]]
