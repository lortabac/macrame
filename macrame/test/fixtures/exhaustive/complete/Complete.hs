-- Every macro is complete. No export list, so GHC never warns about a
-- type used only in a head.
module Complete where

import Macrame

allOf :: Macro ([Expr] -> Expr)
macro allOf [] = 1
macro allOf (_g : _gs) = 1

-- Complete by its third clause: the first two are tests.
total :: Macro (Expr -> Expr)
macro total [] = 1
macro total (_x : _xs) = 1
macro total _e = 1

data FieldMeta = Optional

-- The metadata clause covers nothing; the plain one covers all.
parser :: Macro (Field -> Expr)
macro parser (_f :@ Optional :: _) = 1
macro parser (_f :: _) = 1

same :: Macro (Expr -> Expr -> Expr)
macro same _x _x = 1
macro same _x _y = 1

data Shape = Circle Expr | Square Expr

area :: Macro (Shape -> Expr)
macro area (Circle _r) = 1
macro area (Square _s) = 1

ctor :: Macro (Constr -> Expr)
macro ctor (RecCon _c _fs) = 1
macro ctor (PosCon _c _tys) = 1

data Tree = Leaf Var | Node [Tree]

tree :: Macro (Tree -> Expr)
macro tree (Leaf _v) = 1
macro tree (Node []) = 1
macro tree (Node (_t : _ts)) = 1

lengths :: Macro ([Expr] -> Expr)
macro lengths [] = 1
macro lengths [_] = 1
macro lengths (_ : _ : _) = 1

pairs :: Macro (([Expr], [Expr]) -> Expr)
macro pairs ([], _ys) = 1
macro pairs ((_x : _xs), _ys) = 1

unit :: Macro (() -> Expr)
macro unit () = 1

fields :: Macro ([Field] -> Expr)
macro fields [] = 1
macro fields ((_n :: _t) : _fs) = 1

greeting :: Macro (Str -> Expr)
macro greeting "hello" = 1
macro greeting _s = 1

applyTo :: Macro (a -> Macro (a -> Expr) -> Expr)
macro applyTo _x _k = 1

-- A shape with no tags has no values.
data Empty

none :: Macro ([Empty] -> Expr)
macro none [] = 1
