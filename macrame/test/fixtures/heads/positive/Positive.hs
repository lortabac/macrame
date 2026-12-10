{-# LANGUAGE TemplateHaskellQuotes #-}

-- Every form of pattern at every sort. No export list, so GHC never
-- warns about a type used only in a head. Every macro is complete,
-- and every variable is used or starts with _.
module Positive where

import Macrame

data Desc = Record Con [Field]

data Tree = Leaf Var | Node [Tree]

newtype Wrap = Wrap Expr

data Meta = Hidden | Key Str | Default Expr | A | B

-- Every sort.

wild :: Macro (Expr -> Expr)
macro wild _ = 1

asPattern :: Macro ((Expr, Ty) -> Expr)
macro asPattern _x@(_a, _b) = 1

hidden :: Macro (Expr -> Expr)
macro hidden (_x :@ Hidden) = 1
macro hidden (_x :@ Key _k :@ Default _d) = 1
macro hidden ((_x :@ A) :@ B) = 1
macro hidden (_x :@ (Key _k)) = 1
macro hidden _x = 1

same :: Macro (Expr -> Expr -> Expr)
macro same _x _x = 1
macro same _x _y = 2

-- Lists.

allOf :: Macro ([Expr] -> Expr)
macro allOf [] = 1
macro allOf (_g : _gs) = 1

lists :: Macro ([Expr] -> Expr)
macro lists [_a, _b] = 1
macro lists (_a : _b : _cs) = 1
macro lists (_a : [_b]) = 1
macro lists ([_a] :@ Hidden) = 1
macro lists _xs = 1

-- Tuples and unit.

tuples :: Macro ((Expr, Ty, Var) -> () -> Expr)
macro tuples (_a, _b, _c) () = 1

-- Annotations.

annotated :: Macro (Var ::: Ty -> Field -> Expr)
macro annotated (_p :: _t) (_f :: _) = 1

typeOf :: Macro (Var ::: Ty -> Ty)
macro typeOf (_ :: _t) = [t| Int |]

visible :: Macro ([Field] -> Decls)
macro visible ((_ :@ Hidden :: _) : _fs) = [d| |]
macro visible _fs = [d| |]

-- Shapes.

record :: Macro (Desc -> Decls)
macro record (Record T _fields) = [d| data T = T |]

tree :: Macro (Tree -> Expr)
macro tree (Leaf _v) = 1
macro tree (Node [Leaf _v, _t]) = 1
macro tree (Node _ts) = 1

wrapped :: Macro (Wrap -> Expr)
macro wrapped (Wrap _e) = 1

constructor :: Macro (Constr -> Ty)
macro constructor (RecCon C _fs) = [t| C |]
macro constructor (PosCon C []) = [t| C |]
macro constructor (PosCon C _tys) = [t| C |]

field :: Macro (Field -> Expr)
macro field (_name :: _ty) = 1

-- Con and Str.

named :: Macro (Con -> Ty)
macro named T = [t| T |]

lowerCon :: Macro (Con -> Expr)
macro lowerCon _c = 1

greeting :: Macro (Str -> Expr)
macro greeting "hello" = 1
macro greeting _s = 2

-- Tests at Expr.

literals :: Macro (Expr -> Expr)
macro literals 1 = 1
macro literals (-1) = 2
macro literals 0x10 = 3
macro literals 2.5 = 4
macro literals 'c' = 5
macro literals "s" = 6
macro literals _e = 7

total :: Macro (Expr -> Expr)
macro total (Just _x) = 1
macro total Nothing = 2
macro total _e = 3

parser :: Macro (Expr -> Expr)
macro parser (_a, _b) = 1
macro parser () = 2
macro parser [_a, _b] = 3
macro parser (_a : _as) = 4
macro parser (_p :: _t) = 5
macro parser ((,) _a _b) = 6
macro parser _e = 7

-- Tests at Ty.

types :: Macro (Ty -> Ty)
macro types (Maybe _t) = [t| Int |]
macro types Int = [t| Int |]
macro types (_a, _b) = [t| Int |]
macro types [_a] = [t| Int |]
macro types [] = [t| Int |]
macro types (_p : _ps) = [t| Int |]
macro types 3 = [t| Int |]
macro types "s" = [t| Int |]
macro types (_p :: _k) = [t| Int |]
macro types _t = [t| Int |]

-- A macro passed by name.

applyTo :: Macro (Macro (Expr -> Expr) -> Expr -> Expr)
macro applyTo _f _x = 1
