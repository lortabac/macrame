{-# LANGUAGE GADTs #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedSums #-}

-- A spread where no spread can stand: one macro per case.
module Misplaced where

import Macrame

data R = R {f :: Int}

data Tag = Note

wholeBody :: Macro ([Expr] -> Expr)
macro wholeBody xs = spread xs

parenthesised :: Macro ([Expr] -> Expr)
macro parenthesised xs = (spread xs)

spineHead :: Macro ([Expr] -> Expr -> Expr)
macro spineHead xs y = spread xs y

operand :: Macro (Expr -> [Expr] -> Expr)
macro operand x xs = x + spread xs

consOperand :: Macro (Expr -> [Expr] -> Expr)
macro consOperand x xs = [x : spread xs]

typeOperand :: Macro ([Ty] -> Ty)
macro typeOperand tys = [t| Int ~ spread tys |]

infixField :: Macro ([Ty] -> Decls)
macro infixField tys = [d|
    data T = (spread tys) :+ Int
  |]

annotated :: Macro ([Expr] -> Expr)
macro annotated xs = (spread xs :: Int)

typeForm :: Macro ([Ty] -> Expr)
macro typeForm tys = id (type (spread tys))

lambdaBody :: Macro ([Expr] -> Expr)
macro lambdaBody xs = \x -> spread xs

caseBody :: Macro ([Expr] -> Expr)
macro caseBody xs = \x -> case x of _ -> spread xs

ifBranch :: Macro ([Expr] -> Expr)
macro ifBranch xs = \x -> if x then spread xs else 0

doStatement :: Macro ([Expr] -> Expr)
macro doStatement xs = do spread xs

arrowLeft :: Macro ([Ty] -> Ty)
macro arrowLeft tys = [t| spread tys -> Int |]

arrowRight :: Macro ([Ty] -> Ty)
macro arrowRight tys = [t| Int -> spread tys |]

gadtField :: Macro ([Ty] -> Decls)
macro gadtField tys = [d|
    data T where
      C :: spread tys -> T
  |]

gadtMarked :: Macro ([Ty] -> Decls)
macro gadtMarked tys = [d|
    data T where
      C :: !(spread tys) -> T
  |]

generator :: Macro ([Expr] -> Expr)
macro generator xs = [x | x <- spread xs]

guard :: Macro ([Expr] -> Expr)
macro guard xs = [1 | spread xs]

construction :: Macro ([Expr] -> Expr)
macro construction xs = R {f = spread xs}

update :: Macro ([Expr] -> Expr)
macro update xs = \r -> r {f = spread xs}

labelConstruction :: Macro ([Expr] -> Expr)
macro labelConstruction xs = R {spread = xs}

labelPun :: Macro ([Expr] -> Expr)
macro labelPun xs = \R {spread} -> [spread xs]

unboxedSum :: Macro ([Expr] -> Expr)
macro unboxedSum xs = (# spread xs | #)

signature :: Macro ([Ty] -> Decls)
macro signature tys = [d|
    s :: spread tys
    s = undefined
  |]

instanceHead :: Macro ([Ty] -> Decls)
macro instanceHead cs = [d|
    instance spread cs
  |]

standaloneDeriving :: Macro ([Ty] -> Decls)
macro standaloneDeriving cs = [d|
    deriving instance spread cs
  |]

beforeTag :: Macro ([Expr] -> Expr)
macro beforeTag xs = spread xs :@ Note
