{-# LANGUAGE Arrows #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE ViewPatterns #-}

-- Reads and fresh names inside a form that hides its names.
module ScopeHidden where

import Language.Haskell.TH (listE)
import Macrame

data P = P Int Int

g :: a -> a
g = id

inProc :: Macro ([Ty] -> Expr)
macro inProc tys = \(P (Spread xs)) -> proc y -> g (each [ show x | x <- xs ]) -< y
  where xs = freshLocals tys

inSplice :: Macro ([Ty] -> Expr)
macro inSplice tys = \(P (Spread xs)) -> $(g (each [ show x | x <- xs ]))
  where xs = freshLocals tys

inTypedSplice :: Macro ([Ty] -> Expr)
macro inTypedSplice tys = \(P (Spread xs)) -> $$(g (each [ show x | x <- xs ]))
  where xs = freshLocals tys

inTypeSplice :: Macro ([Ty] -> Expr)
macro inTypeSplice tys = \(P (Spread xs)) -> (1 :: $(g (each [ show x | x <- xs ])))
  where xs = freshLocals tys

inDeclSplice :: Macro (Var -> [Ty] -> Decls)
macro inDeclSplice f tys = [d|
    f (P (Spread xs)) = 1
    $(g (each [ show x | x <- xs ]))
  |]
  where xs = freshLocals tys

inSynonym :: Macro ([Ty] -> Decls)
macro inSynonym tys = [d|
    pattern Q y <- (g (each [ show x | x <- xs ]) -> y)
  |]
  where xs = freshLocals tys

generatorAndVariable :: Macro ([Ty] -> Expr)
macro generatorAndVariable tys = \(P (Spread xs)) -> proc y -> g (each [ x | x <- xs ]) -< y
  where xs = freshLocals tys

variableInProc :: Macro ([Ty] -> Expr)
macro variableInProc tys = \(P (Spread xs)) ->
  each [ proc y -> g x -< y | x <- xs ]
  where xs = freshLocals tys

variableInSplice :: Macro ([Ty] -> Expr)
macro variableInSplice tys = \(P (Spread xs)) ->
  each [ $(g x) | x <- xs ]
  where xs = freshLocals tys

variableTwice :: Macro ([Ty] -> Expr)
macro variableTwice tys = \(P (Spread xs)) ->
  each [ $(g x x) | x <- xs ]
  where xs = freshLocals tys

patternSpliceView :: Macro ([Ty] -> Expr)
macro patternSpliceView tys = \(P (Spread xs)) $(g (each [ show x | x <- xs ])) -> 1
  where xs = freshLocals tys

unboundInProc :: Macro ([Ty] -> Expr)
macro unboundInProc tys = proc y -> g (each [ show x | x <- xs ]) -< y
  where xs = freshLocals tys

asPatternInProc :: Macro ([Ty] -> Expr)
macro asPatternInProc tys = \(P (Spread xs)) -> proc y -> g (each [ (x, z) | z@x <- xs ]) -< y
  where xs = freshLocals tys

mixed :: Macro ([Ty] -> Expr)
macro mixed tys = \(P (Spread xs)) ->
  each [ $(g (each [ (x, y) | y <- xs ])) | x <- xs ]
  where xs = freshLocals tys

inCommand :: Macro ([Ty] -> Expr)
macro inCommand tys = \(P (Spread xs)) ->
  proc y -> do { z <- g -< each [ x | x <- xs ]; g -< z }
  where xs = freshLocals tys
