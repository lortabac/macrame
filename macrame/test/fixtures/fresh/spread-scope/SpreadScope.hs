{-# LANGUAGE Arrows #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE ViewPatterns #-}

-- A spread of a fresh list outside the scope of the pattern that binds
-- it, in each place where a spread can be read.
module SpreadScope where

import Macrame

data P = P Int Int

data Pos = Pos Con [Ty]

g :: a -> a
g = id

count :: Macro ([Expr] -> Expr)
macro count es = each [ show e | e <- es ]

constTy :: Macro ([Expr] -> Ty)
macro constTy _es = [t| Int |]

bad :: Macro (Pos -> Expr)
macro bad (Pos C tys) =
    (\(C (Spread xs)) -> 0, C (spread xs))
  where xs = freshLocals tys

-- No Spread.
wholeBody :: Macro ([Ty] -> [Expr])
macro wholeBody tys = [spread xs]
  where xs = freshLocals tys

noSpread :: Macro ([Ty] -> Expr)
macro noSpread tys = \y -> g y (spread xs)
  where xs = freshLocals tys

mixedReads :: Macro ([Ty] -> Expr)
macro mixedReads tys = \y -> (y, [spread xs], each [ x | x <- xs ])
  where xs = freshLocals tys

-- Outside, in each place that takes a spread.
inCode :: Macro ([Ty] -> Expr)
macro inCode tys = \v -> case v of { Left (P (Spread xs)) -> 0; Right f -> f (spread xs) }
  where xs = freshLocals tys

inTerms :: Macro ([Ty] -> Expr)
macro inTerms tys = (\(P (Spread xs)) -> 0, [1, spread xs], (1, spread xs), g (spread xs))
  where xs = freshLocals tys

inArgument :: Macro ([Ty] -> Expr)
macro inArgument tys = (\(P (Spread xs)) -> 0, expand count [spread xs])
  where xs = freshLocals tys

inTail :: Macro ([Ty] -> Expr)
macro inTail tys = (\(P (Spread xs)) -> 0, expand count (1 : [spread xs]))
  where xs = freshLocals tys

inSpread :: Macro ([Ty] -> Expr)
macro inSpread tys = (\(P (Spread xs)) -> 0, g (spread [1, spread xs]))
  where xs = freshLocals tys

inGenerator :: Macro ([Ty] -> Expr)
macro inGenerator tys = (\(P (Spread xs)) -> 0, each [ y | y <- [spread xs] ])
  where xs = freshLocals tys

inUseInType :: Macro ([Ty] -> Expr)
macro inUseInType tys = (\(P (Spread xs)) -> 0, 1 :: expand constTy [spread xs])
  where xs = freshLocals tys

viewLeft :: Macro ([Ty] -> Expr)
macro viewLeft tys = \(g [spread xs] -> y, P (Spread xs)) -> y
  where xs = freshLocals tys

letView :: Macro ([Ty] -> Expr)
macro letView tys = \v w -> let { P (Spread xs) = v; (g (spread xs) -> y) = w } in y
  where xs = freshLocals tys

letBody :: Macro ([Ty] -> Expr)
macro letBody tys = \v -> g (spread xs) (let P (Spread xs) = v in 1)
  where xs = freshLocals tys

-- In a qualifier of the loop.
ownQualifier :: Macro (Var -> [Ty] -> Decls)
macro ownQualifier f tys = [d|
    each f (P (Spread xs)) | y <- [spread xs] = y
  |]
  where xs = freshLocals tys

-- In a form that hides its names.
inProc :: Macro ([Ty] -> Expr)
macro inProc tys = \(P (Spread xs)) -> proc y -> g (spread xs) -< y
  where xs = freshLocals tys

inProcArgument :: Macro ([Ty] -> Expr)
macro inProcArgument tys = \(P (Spread xs)) -> proc y -> g -< expand count [spread xs]
  where xs = freshLocals tys

inSplice :: Macro ([Ty] -> Expr)
macro inSplice tys = \(P (Spread xs)) -> $(g [spread xs])
  where xs = freshLocals tys

inTypeSplice :: Macro ([Ty] -> Expr)
macro inTypeSplice tys = \(P (Spread xs)) -> (1 :: $(g [spread xs]))
  where xs = freshLocals tys

inSynonym :: Macro ([Ty] -> Decls)
macro inSynonym tys = [d|
    pattern Q y <- (g (spread xs) -> y)
  |]
  where xs = freshLocals tys

generatorInProc :: Macro ([Ty] -> Expr)
macro generatorInProc tys = \(P (Spread xs)) -> proc y -> g (each [ z | z <- [spread xs] ]) -< y
  where xs = freshLocals tys
