{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- One macro per form of sort. The spec test "agreement" reads each
-- sort here from syntax, and in User from the stub's type.
module Defs where

import Data.Kind (Type)
import GHC.Exts (LiftedRep, TYPE)
import Macrame
import qualified Macrame as M
import qualified Shapes

data Desc = Desc Con [Field] (Var ::: Ty) ()

data Tree = Leaf Var | Node [Tree] (Tree, Tree)

newtype Wrap = Wrap Expr

data Empty

data Two = Var `Both` Var

-- Shapes that only syntax could tell apart from plain ones.
data EmptyRecord = EmptyRecord {}

data NoForall = forall. NoForall Expr

data NoContext = () => NoContext Expr

data Kinded :: Type

data Lifted :: TYPE LiftedRep

type KindType = Type

data KindSynonym :: KindType

type Standalone :: Type
data Standalone = Standalone Expr

type E = Expr

type Twice a = (a, a)

type Id a = a

type Apply f = f Expr

type First a b = a

type Ignore x = Expr

type M = Macro

type R = Expr -> Expr

localShape :: Macro (Desc -> Expr)
macro localShape _x = 1

recursiveShape :: Macro (Tree -> Expr)
macro recursiveShape _x = 1

bool :: Macro (Bool -> Expr)
macro bool _x = 1

constr :: Macro (Constr -> [Constr] -> Decls)
macro constr _x _y = [d| |]

importedShape :: Macro (Shapes.RecordDesc -> Expr)
macro importedShape _x = 1

localSynonym :: Macro (E -> E)
macro localSynonym _x = 1

importedSynonyms :: Macro (Shapes.Pair Expr -> Shapes.Exprs -> Expr)
macro importedSynonyms _x _y = 1

polyKinded :: Macro (First Expr Ty -> Ignore Int -> Expr)
macro polyKinded _x _y = 1

bareMacro :: M (Expr -> R)
macro bareMacro _x _y = 1

annotated :: Macro (Field -> Var ::: Ty -> (Var ::: Ty) ::: Ty)
macro annotated _x _y = (x :: t) :: u

nested :: Macro (Macro (Expr -> Expr) -> Macro Ty)
macro nested _f = tyOnly

nestedDecls :: Macro (Macro (Expr -> Decls) -> Decls)
macro nestedDecls _f = [d| |]

variables :: Macro (a -> Macro (a -> b) -> b)
macro variables x k = expand k x

lists :: Macro ([Expr] -> [[Ty]] -> [Expr])
macro lists _x _y = []

tuples :: Macro ((Expr, Ty) -> (Var, Con, Str) -> (Expr, Expr))
macro tuples _x _y = (1, 2)

unit :: Macro (() -> ())
macro unit _x = ()

qualified :: Macro (M.Expr -> M.Ty)
macro qualified _x = [t| Int |]

shapes :: Macro (Wrap -> Empty -> Two -> Expr)
macro shapes _x _y _z = 1

plainShapes :: Macro (EmptyRecord -> NoForall -> NoContext -> Kinded -> Lifted -> Expr)
macro plainShapes _a _b _c _d _e = 1

kindShapes :: Macro (KindSynonym -> Standalone -> Expr)
macro kindShapes _x _y = 1

nestedSynonyms :: Macro (Twice (Twice Expr) -> Id (Id Expr) -> Apply [])
macro nestedSynonyms _x _y = []

tyOnly :: Macro Ty
macro tyOnly = [t| Int |]
