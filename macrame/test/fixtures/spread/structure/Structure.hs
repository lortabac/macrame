-- A spread as a part of a structure, not of code: one macro per case.
module Structure where

import Macrame

data Opt = Opt Expr

pairOf :: Macro ((Expr, Expr) -> Expr)
macro pairOf (a, b) = [a, b]

shape :: Macro (Opt -> Expr)
macro shape (Opt e) = e

data Tag = Note Expr

tuple :: Macro ([Expr] -> Expr)
macro tuple xs = expand pairOf (1, spread xs)

tupleSize :: Macro ([Expr] -> Expr)
macro tupleSize xs = expand pairOf (spread xs, 1, 2)

tag :: Macro ([Expr] -> Expr)
macro tag xs = expand shape (Opt (spread xs))

tagCount :: Macro ([Expr] -> Expr)
macro tagCount xs = expand shape (Opt 1 (spread xs))

metadata :: Macro ([Expr] -> Expr)
macro metadata xs = 1 :@ Note (spread xs)
