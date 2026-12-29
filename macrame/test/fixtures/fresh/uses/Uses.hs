{-# LANGUAGE TemplateHaskellQuotes #-}

-- Nothing can use a fresh list yet: one macro per use.
module Uses where

import Macrame
import Macrame.Shapes (RecordDesc (..))

data C = C Int

exprs :: Macro ([Expr] -> Expr)
macro exprs _es = 1

expr :: Macro (Expr -> Expr)
macro expr _e = 1

ty :: Macro (Ty -> Expr)
macro ty _t = 1

var :: Macro (Var -> Expr)
macro var _v = 1

con :: Macro (Con -> Expr)
macro con _c = 1

str :: Macro (Str -> Expr)
macro str _s = 1

higher :: Macro (Macro (Expr -> Expr) -> Expr)
macro higher _m = 1

pair :: Macro ((Var, Expr) -> Expr)
macro pair _p = 1

field :: Macro (Field -> Expr)
macro field _f = 1

shape :: Macro (RecordDesc -> Expr)
macro shape _s = 1

-- The list of a generator.
m1 :: Macro ([Ty] -> Expr)
macro m1 tys = each [ x | x <- xs ]
  where xs = freshLocals tys

m2 :: Macro ([Ty] -> Expr)
macro m2 tys = each [ x | x <- 1 : xs ]
  where xs = freshLocals tys

m3 :: Macro ([Ty] -> Expr)
macro m3 tys = each [ x | x <- [spread xs] ]
  where xs = freshLocals tys

-- spread in an expression.
m4 :: Macro ([Ty] -> Expr)
macro m4 tys = id (spread xs)
  where xs = freshLocals tys

m5 :: Macro ([Ty] -> Expr)
macro m5 tys = id (spread (1 : xs))
  where xs = freshLocals tys

m6 :: Macro ([Ty] -> Expr)
macro m6 tys = \y -> id y (spread xs)
  where xs = freshLocals tys

m7 :: Macro ([Ty] -> [Expr])
macro m7 tys = [spread xs]
  where xs = freshLocals tys

-- spread in a type.
m8 :: Macro ([Ty] -> Ty)
macro m8 tys = [t| Either (spread xs) |]
  where xs = freshLocals tys

m9 :: Macro ([Ty] -> Decls)
macro m9 tys = [d|
    f :: (spread xs) => Int
    f = 1
  |]
  where xs = freshLocals tys

m10 :: Macro ([Ty] -> Decls)
macro m10 tys = [d|
    data T = T Int deriving (spread xs)
  |]
  where xs = freshLocals tys

m11 :: Macro ([Ty] -> [Ty])
macro m11 tys = [spread xs]
  where xs = freshLocals tys

-- spread in other lists.
m12 :: Macro ([Ty] -> [Var])
macro m12 tys = [spread xs]
  where xs = freshLocals tys

m13 :: Macro ([Ty] -> Decls)
macro m13 tys = [d|
    data T = Spread xs
  |]
  where xs = freshLocals tys

m14 :: Macro ([Ty] -> Decls)
macro m14 tys = [d|
    data T = T {spread :: xs}
  |]
  where xs = freshLocals tys

-- In an expression.
m15 :: Macro ([Ty] -> Expr)
macro m15 tys = id xs
  where xs = freshLocals tys

m16 :: Macro ([Ty] -> Expr)
macro m16 tys = \y -> (y, xs)
  where xs = freshLocals tys

m17 :: Macro ([Ty] -> Expr)
macro m17 tys = id (1 : xs)
  where xs = freshLocals tys

m18 :: Macro ([Ty] -> Expr)
macro m18 tys = xs
  where xs = freshLocals tys

m19 :: Macro ([Ty] -> Expr)
macro m19 tys = expand expr xs
  where xs = freshLocals tys

-- In a type.
m20 :: Macro ([Ty] -> Ty)
macro m20 tys = [t| Maybe xs |]
  where xs = freshLocals tys

m21 :: Macro ([Ty] -> Ty)
macro m21 tys = [t| xs |]
  where xs = freshLocals tys

m22 :: Macro ([Ty] -> Expr)
macro m22 tys = expand ty xs
  where xs = freshLocals tys

-- A name that is bound or declared, an operator.
m23 :: Macro ([Ty] -> Decls)
macro m23 tys = [d|
    xs = 1
  |]
  where xs = freshLocals tys

m24 :: Macro ([Ty] -> Decls)
macro m24 tys = [d|
    xs y = y
  |]
  where xs = freshLocals tys

m25 :: Macro ([Ty] -> Decls)
macro m25 tys = [d|
    xs :: Int
  |]
  where xs = freshLocals tys

m26 :: Macro ([Ty] -> Decls)
macro m26 tys = [d|
    data T = T {xs :: Int}
  |]
  where xs = freshLocals tys

m27 :: Macro ([Ty] -> Expr)
macro m27 tys = 1 `xs` 2
  where xs = freshLocals tys

m28 :: Macro ([Ty] -> Ty)
macro m28 tys = [t| forall xs. Int |]
  where xs = freshLocals tys

-- A pattern variable.
m29 :: Macro ([Ty] -> Expr)
macro m29 tys = \xs -> 1
  where xs = freshLocals tys

m30 :: Macro ([Ty] -> Expr)
macro m30 tys = case 1 of xs -> 1
  where xs = freshLocals tys

-- The name of a macro.
m31 :: Macro ([Ty] -> Expr)
macro m31 tys = expand xs 1
  where xs = freshLocals tys

-- An argument at another sort.
m32 :: Macro ([Ty] -> Expr)
macro m32 tys = expand exprs xs
  where xs = freshLocals tys

m33 :: Macro ([Ty] -> Expr)
macro m33 tys = expand exprs (1 : xs)
  where xs = freshLocals tys

m34 :: Macro ([Ty] -> Expr)
macro m34 tys = expand var xs
  where xs = freshLocals tys

m35 :: Macro ([Ty] -> Expr)
macro m35 tys = expand con xs
  where xs = freshLocals tys

m36 :: Macro ([Ty] -> Expr)
macro m36 tys = expand str xs
  where xs = freshLocals tys

m37 :: Macro ([Ty] -> Expr)
macro m37 tys = expand higher xs
  where xs = freshLocals tys

m38 :: Macro ([Ty] -> Expr)
macro m38 tys = expand pair xs
  where xs = freshLocals tys

m39 :: Macro ([Ty] -> Expr)
macro m39 tys = expand shape xs
  where xs = freshLocals tys

-- A part of a structure.
m40 :: Macro ([Ty] -> Expr)
macro m40 tys = expand pair (xs, 1)
  where xs = freshLocals tys

m41 :: Macro ([Ty] -> Expr)
macro m41 tys = expand pair (y, xs)
  where xs = freshLocals tys

m42 :: Macro ([Ty] -> Expr)
macro m42 tys = expand field (xs :: Int)
  where xs = freshLocals tys

m43 :: Macro ([Ty] -> Expr)
macro m43 tys = expand shape (Record xs [])
  where xs = freshLocals tys

-- A body.
m44 :: Macro ([Ty] -> [Expr])
macro m44 tys = xs
  where xs = freshLocals tys

m45 :: Macro ([Ty] -> [Expr])
macro m45 tys = 1 : xs
  where xs = freshLocals tys

m46 :: Macro ([Ty] -> Var)
macro m46 tys = xs
  where xs = freshLocals tys

m47 :: Macro ([Ty] -> Con)
macro m47 tys = xs
  where xs = freshLocals tys

m48 :: Macro ([Ty] -> Str)
macro m48 tys = xs
  where xs = freshLocals tys

m49 :: Macro ([Ty] -> (Var, Expr))
macro m49 tys = xs
  where xs = freshLocals tys

m50 :: Macro ([Ty] -> RecordDesc)
macro m50 tys = xs
  where xs = freshLocals tys

m51 :: Macro ([Ty] -> Decls)
macro m51 tys = xs
  where xs = freshLocals tys

-- Spread in a pattern.
m52 :: Macro ([Ty] -> Expr)
macro m52 tys = \e -> case e of C (Spread xs) -> 1
  where xs = freshLocals tys
