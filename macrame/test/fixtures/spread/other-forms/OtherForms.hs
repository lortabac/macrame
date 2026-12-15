{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}

-- A spread in a form that takes none: one macro per case.
module OtherForms where

import Macrame

unboxed :: Macro (Expr -> [Expr] -> Expr)
macro unboxed x xs = (# x, spread xs #)

unboxedType :: Macro ([Ty] -> Ty)
macro unboxedType tys = [t| (# Int, spread tys #) |]

promoted :: Macro ([Ty] -> Ty)
macro promoted tys = [t| Proxy '(Int, spread tys) |]

section :: Macro (Expr -> [Expr] -> Expr)
macro section x xs = (x, , spread xs)

enumeration :: Macro (Expr -> [Expr] -> Expr)
macro enumeration a xs = [a .. spread xs]

comprehension :: Macro ([Expr] -> [Expr] -> Expr)
macro comprehension xs ys = [spread xs | _ <- ys]

typeApplication :: Macro (Expr -> [Ty] -> Expr)
macro typeApplication f tys = f @(spread tys)

kindApplication :: Macro ([Ty] -> Ty)
macro kindApplication ks = [t| Proxy @(spread ks) |]

familyKind :: Macro ([Ty] -> Decls)
macro familyKind ks = [d|
    type instance F @(spread ks) a = a
  |]

nested :: Macro ([Expr] -> Expr)
macro nested xs = [spread (spread xs)]

data Proxy a = Proxy
