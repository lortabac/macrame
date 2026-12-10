-- Bad uses of ':@' in heads.
module MalformedMetadata where

import Macrame (Expr, Macro)

data Meta = A | B

m1 :: Macro (Expr -> Expr)
macro m1 (x :@ y) = 1

m2 :: Macro (Expr -> Expr)
macro m2 (x :@ 3) = 1

m3 :: Macro (Expr -> Expr)
macro m3 (x :@ (A :@ B)) = 1

m4 :: Macro ([Expr] -> Expr)
macro m4 (x :@ A : xs) = 1

m5 :: Macro ([Expr] -> Expr)
macro m5 (x : xs :@ A) = 1

m6 :: Macro (Expr -> Expr)
macro m6 (x :@ A :| y) = 1

m7 :: Macro (Expr -> Expr)
macro m7 (x :@ A `Pair` y) = 1
