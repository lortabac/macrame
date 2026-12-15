{-# LANGUAGE TemplateHaskellQuotes #-}

-- Type uses in the bodies of macros.
module InGeneratedCode where

import Macrame

pair :: Macro (Ty -> Ty)

macro pair t = [t| (t, t) |]

quad :: Macro (Ty -> Ty)

macro quad t = [t| expand pair (expand pair t) |]

ex :: Macro Expr

macro ex = ((1, 2) :: expand pair Int)

decl :: Macro (Var -> Decls)

macro decl v =
  [d|
    v :: expand pair Int
    v = (1, 2)
    |]

expand decl n

w :: expand quad Int
w = ((1, 2), (3, 4))

z :: (Int, Int)
z = expand ex
