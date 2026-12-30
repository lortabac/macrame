-- freshLocals is an ordinary name in a body. Alone in a name binding, it
-- is a variable or a placeholder of that name.
module OrdinaryName where

import Macrame

freshLocals :: [Int] -> Int
freshLocals = length

inBody :: Macro (Expr -> Expr)
macro inBody xs = freshLocals xs

called :: Int
called = expand inBody [1, 2]

headVariable :: Macro (Var -> Expr)
macro headVariable freshLocals = (freshLocals, label, same)
  where
    label = show ("a" ++ freshLocals)
    same = freshLocals

variable :: ([Int] -> Int, String, [Int] -> Int)
variable = expand headVariable sum

placeholder :: Macro (Var -> Expr)
macro placeholder v = (freshLocals, label)
  where
    freshLocals = v
    label = show freshLocals

built :: ([Int] -> Int, String)
built = expand placeholder product
