{-# LANGUAGE TemplateHaskellQuotes #-}

module Positive where

import Macrame
import qualified Macrame as M
import Shapes (RecordDesc)
import qualified Shapes

-- Local shapes.
data Desc = Desc Con [Field]

data Tree = Leaf Var | Node [Tree]

newtype Wrap = Wrap Expr

data Empty

data Two = Var `Both` Var

-- Local synonyms.
type E = Expr

type Twice a = (a, a)

type Id a = a

type First a b = a

type Ignore x = Expr

type Apply f = f Expr

type M = Macro

type R = Expr -> Expr

expr :: Macro Expr
macro expr = 1

leaves :: Macro (Expr -> Ty -> Var -> Con -> Str -> Expr)
macro leaves _a _b _c _d _e = 1

decls :: Macro (Expr -> Decls)
macro decls _x = [d| |]

ty :: Macro (Expr -> Ty)
macro ty _x = [t| Int |]

lists :: Macro ([[Expr]] -> [Ty])
macro lists _x = []

tuples :: Macro ((Expr, Ty) -> (Var, Con, Str) -> ())
macro tuples _x _y = ()

unit :: Macro (() -> Expr)
macro unit _x = 1

annotated :: Macro (Var ::: Ty -> (Var ::: Ty) ::: Ty -> Expr)
macro annotated _x _y = 1

repetition :: Macro (Field -> [Constr] -> Expr)
macro repetition _x _y = 1

bool :: Macro (Bool -> Expr)
macro bool _x = 1

localShapes :: Macro (Desc -> Tree -> Wrap -> Empty -> Two -> Expr)
macro localShapes _a _b _c _d _e = 1

importedShapes :: Macro (RecordDesc -> Shapes.RecordDesc -> Expr)
macro importedShapes _x _y = 1

nested :: Macro (Macro (Expr -> Expr) -> Macro (Expr -> Decls) -> Decls)
macro nested _f _g = [d| |]

variables :: Macro (a -> Macro (a -> b) -> b)
macro variables x k = expand k x

qualified :: M.Macro (M.Expr -> M.Macro M.Expr)
macro qualified _x = expr

synonyms :: M (E -> Twice E -> Twice (Twice Expr) -> Id (Id Expr) -> First Expr Ty -> Ignore Int -> Apply [] -> R)
macro synonyms _a _b _c _d _e _f _g _h = 1

imported :: Macro (Shapes.Pair Expr -> Shapes.Exprs -> Expr)
macro imported _x _y = 1
