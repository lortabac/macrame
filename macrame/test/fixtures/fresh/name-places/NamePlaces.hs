{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeApplications #-}

-- A fresh name anywhere but in an expression: one macro per place.
module NamePlaces where

import Macrame

data P = P Int Int

data Sh = Sh Var Expr

data R = R {fld :: Int}

var :: Macro (Var -> Expr)
macro var _v = 1

con :: Macro (Con -> Expr)
macro con _c = 1

str :: Macro (Str -> Expr)
macro str _s = 1

ty :: Macro (Ty -> Expr)
macro ty _t = 1

higher :: Macro (Macro (Expr -> Expr) -> Expr)
macro higher _m = 1

exprs :: Macro ([Expr] -> Expr)
macro exprs _es = 1

pair :: Macro ((Var, Expr) -> Expr)
macro pair _p = 1

shape :: Macro (Sh -> Expr)
macro shape _s = 1

letBinder :: Macro ([Ty] -> Expr)
macro letBinder tys = \(P (Spread xs)) ->
  each [ let x = 1 in 2 | x <- xs ]
  where xs = freshLocals tys

localFunction :: Macro ([Ty] -> Expr)
macro localFunction tys = \(P (Spread xs)) ->
  each [ let x y = y in 2 | x <- xs ]
  where xs = freshLocals tys

lambdaVariable :: Macro ([Ty] -> Expr)
macro lambdaVariable tys = \(P (Spread xs)) ->
  each [ \x -> 1 | x <- xs ]
  where xs = freshLocals tys

caseVariable :: Macro ([Ty] -> Expr)
macro caseVariable tys = \(P (Spread xs)) ->
  each [ case v of x -> 1 | x <- xs ]
  where xs = freshLocals tys

fieldConstruction :: Macro ([Ty] -> Expr)
macro fieldConstruction tys = \(P (Spread xs)) ->
  each [ R {x = 1} | x <- xs ]
  where xs = freshLocals tys

fieldUpdate :: Macro ([Ty] -> Expr)
macro fieldUpdate tys = \(P (Spread xs)) ->
  each [ r {x = 1} | x <- xs ]
  where xs = freshLocals tys

inType :: Macro ([Ty] -> Expr)
macro inType tys = \(P (Spread xs)) ->
  each [ (v :: x) | x <- xs ]
  where xs = freshLocals tys

boundType :: Macro ([Ty] -> Expr)
macro boundType tys = \(P (Spread xs)) ->
  each [ (v :: forall x. Int) | x <- xs ]
  where xs = freshLocals tys

backticks :: Macro ([Ty] -> Expr)
macro backticks tys = \(P (Spread xs)) ->
  each [ 1 `x` 2 | x <- xs ]
  where xs = freshLocals tys

nameQuote :: Macro ([Ty] -> Expr)
macro nameQuote tys = \(P (Spread xs)) ->
  each [ 'x | x <- xs ]
  where xs = freshLocals tys

nameExpression :: Macro ([Ty] -> Expr)
macro nameExpression tys = \(P (Spread xs)) ->
  each [ 1 | x <- xs, let n = "a" ++ x ]
  where xs = freshLocals tys

operandOfFresh :: Macro ([Ty] -> Expr)
macro operandOfFresh tys = \(P (Spread xs)) ->
  each [ \(P (Spread ys)) -> 1 | x <- xs, let ys = freshLocals x ]
  where xs = freshLocals tys

asMacro :: Macro ([Ty] -> Expr)
macro asMacro tys = \(P (Spread xs)) ->
  each [ expand x 1 | x <- xs ]
  where xs = freshLocals tys

atVar :: Macro ([Ty] -> Expr)
macro atVar tys = \(P (Spread xs)) ->
  each [ expand var x | x <- xs ]
  where xs = freshLocals tys

atCon :: Macro ([Ty] -> Expr)
macro atCon tys = \(P (Spread xs)) ->
  each [ expand con x | x <- xs ]
  where xs = freshLocals tys

atStr :: Macro ([Ty] -> Expr)
macro atStr tys = \(P (Spread xs)) ->
  each [ expand str x | x <- xs ]
  where xs = freshLocals tys

atTy :: Macro ([Ty] -> Expr)
macro atTy tys = \(P (Spread xs)) ->
  each [ expand ty x | x <- xs ]
  where xs = freshLocals tys

atMacro :: Macro ([Ty] -> Expr)
macro atMacro tys = \(P (Spread xs)) ->
  each [ expand higher x | x <- xs ]
  where xs = freshLocals tys

atList :: Macro ([Ty] -> Expr)
macro atList tys = \(P (Spread xs)) ->
  each [ expand exprs x | x <- xs ]
  where xs = freshLocals tys

inTuple :: Macro ([Ty] -> Expr)
macro inTuple tys = \(P (Spread xs)) ->
  each [ expand pair (x, 1) | x <- xs ]
  where xs = freshLocals tys

atTuple :: Macro ([Ty] -> Expr)
macro atTuple tys = \(P (Spread xs)) ->
  each [ expand pair x | x <- xs ]
  where xs = freshLocals tys

inShape :: Macro ([Ty] -> Expr)
macro inShape tys = \(P (Spread xs)) ->
  each [ expand shape (Sh x 1) | x <- xs ]
  where xs = freshLocals tys

atShape :: Macro ([Ty] -> Expr)
macro atShape tys = \(P (Spread xs)) ->
  each [ expand shape x | x <- xs ]
  where xs = freshLocals tys

inSpreadPattern :: Macro ([Ty] -> Expr)
macro inSpreadPattern tys = \(P (Spread xs)) ->
  each [ \(P (Spread x)) -> 1 | x <- xs ]
  where xs = freshLocals tys

inSpread :: Macro ([Ty] -> Expr)
macro inSpread tys = \(P (Spread xs)) ->
  each [ id (spread x) | x <- xs ]
  where xs = freshLocals tys

asGenerator :: Macro ([Ty] -> Expr)
macro asGenerator tys = \(P (Spread xs)) ->
  each [ y | x <- xs, y <- x ]
  where xs = freshLocals tys

signatureName :: Macro ([Ty] -> Expr)
macro signatureName tys = \(P (Spread xs)) ->
  each [ let { y = 1; x :: Int } in y | x <- xs ]
  where xs = freshLocals tys

typeApplication :: Macro ([Ty] -> Expr)
macro typeApplication tys = \(P (Spread xs)) ->
  each [ id @x 1 | x <- xs ]
  where xs = freshLocals tys

recordPun :: Macro ([Ty] -> Expr)
macro recordPun tys = \(P (Spread xs)) ->
  each [ R {x} | x <- xs ]
  where xs = freshLocals tys

asPatternVar :: Macro ([Ty] -> Expr)
macro asPatternVar tys = \(P (Spread xs)) ->
  each [ \x@(P _ _) -> 1 | x <- xs ]
  where xs = freshLocals tys

operatorSection :: Macro ([Ty] -> Expr)
macro operatorSection tys = \(P (Spread xs)) ->
  each [ (`x` 1) | x <- xs ]
  where xs = freshLocals tys

bodyVar :: Macro ([Ty] -> [Var])
macro bodyVar tys = xs
  where xs = freshLocals tys

-- A loop variable over a spread of the list is an Expr, not a Var.
exprAtVar :: Macro ([Ty] -> Expr)
macro exprAtVar tys = \(P (Spread xs)) ->
  each [ expand var y | y <- [spread xs] ]
  where xs = freshLocals tys
