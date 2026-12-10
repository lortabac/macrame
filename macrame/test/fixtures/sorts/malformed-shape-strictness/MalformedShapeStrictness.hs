module MalformedShapeStrictness where

import Macrame (Expr, Macro)

data Strict = Strict !Expr

data Lazy = Lazy ~Expr

data Unpacked = Unpacked {-# UNPACK #-} !Expr

strict :: Macro (Strict -> Expr)
macro strict _x = 1

lazy :: Macro (Lazy -> Expr)
macro lazy _x = 1

unpacked :: Macro (Unpacked -> Expr)
macro unpacked _x = 1
