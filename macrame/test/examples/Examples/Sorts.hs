-- | Macros whose signatures use shapes and sorts from modules compiled
-- without the plugin (base and macrame), a local recursive shape, and
-- sort variables.
module Examples.Sorts
  ( Tree (..),
    bool,
    constr,
    field,
    tree,
    same,
  )
where

import Macrame (Constr, Expr, Field, Macro, Var)

-- | A recursive shape.
data Tree = Leaf Var | Node [Tree]

-- | Takes a Bool.
bool :: Macro (Bool -> Expr)

macro bool _x = 1

-- | Takes a constructor.
constr :: Macro (Constr -> Expr)

macro constr _x = 1

-- | Takes a field.
field :: Macro (Field -> Expr)

macro field _x = 1

-- | Takes a tree.
tree :: Macro (Tree -> Expr)

macro tree _x = 1

-- | Gives back its argument.
same :: Macro (a -> a)

macro same x = x
