{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spread in the pattern of a generator of a loop: one macro per case.
module PatternGenerator where

import Macrame

comprehension :: Macro ([Expr] -> Expr)
macro comprehension vs = each [ 1 | C (Spread xs) <- vs ]

equation :: Macro ([Expr] -> Decls)
macro equation vs = [d|
    each f y | C (Spread xs) <- vs = y
  |]

alternative :: Macro ([Expr] -> Expr)
macro alternative vs = case 1 of Each D | C (Spread xs) <- vs -> 1

signature :: Macro ([Expr] -> Decls)
macro signature vs = [d|
    each [ f :: Int | C (Spread xs) <- vs ]
  |]

wholePattern :: Macro ([Expr] -> Expr)
macro wholePattern vs = each [ 1 | Spread xs <- vs ]

metadata :: Macro ([Expr] -> Expr)
macro metadata vs = each [ x | x :@ Spread a <- vs ]

nested :: Macro ([Expr] -> Expr)
macro nested vs = each [ each [ y | C (Spread ys) <- x ] | x <- vs ]
