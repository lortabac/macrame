-- Bodies refer to a function, a type, a constructor and a class that
-- Lib does not export. Under -Werror none is reported unused.
module Lib (check, wrap, unbox) where

import Macrame (Expr, Macro, Ty)

helper :: Int -> Int
helper = (+ 1)

newtype Box = Box Int

class Sized a where
  sizeOf :: a -> Int

instance Sized Box where
  sizeOf (Box n) = n

check :: Macro (Expr -> Expr)
macro check x = helper (sizeOf (Box x))

wrap :: Macro Ty
macro wrap = Box

unbox :: Macro (Expr -> Expr)
macro unbox x = case Box x of Box n -> helper n
