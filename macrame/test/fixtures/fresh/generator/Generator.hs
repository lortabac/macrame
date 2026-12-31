{-# LANGUAGE TemplateHaskellQuotes #-}

-- A generator over a fresh list, and what its loop variable can do.
module Generator where

import Macrame

data P = P Int Int

data F = F (Int -> Int) (Int -> Int)

variable :: Macro ([Ty] -> Expr)
macro variable tys = \(P (Spread xs)) -> each [ show x | x <- xs ]
  where xs = freshLocals tys

useVariable :: P -> [String]
useVariable = expand variable [Int, Int]

wildcard :: Macro ([Ty] -> Expr)
macro wildcard tys = \(P (Spread xs)) -> length (each [ () | _ <- xs ])
  where xs = freshLocals tys

useWildcard :: P -> Int
useWildcard = expand wildcard [Int, Int]

asPattern :: Macro ([Ty] -> Expr)
macro asPattern tys = \(P (Spread xs)) -> each [ (show y, show x) | y@x <- xs ]
  where xs = freshLocals tys

useAsPattern :: P -> [(String, String)]
useAsPattern = expand asPattern [Int, Int]

shown :: Macro (Expr -> Expr)
macro shown e = show e

throughMacro :: Macro ([Ty] -> Expr)
macro throughMacro tys = \(P (Spread xs)) -> each [ expand shown x | x <- xs ]
  where xs = freshLocals tys

useThroughMacro :: P -> [String]
useThroughMacro = expand throughMacro [Int, Int]

twice :: Macro (Expr -> Expr)
macro twice e = let y = e in (y, e)

underBinder :: Macro ([Ty] -> Expr)
macro underBinder tys = \(P (Spread xs)) -> each [ expand twice x | x <- xs ]
  where xs = freshLocals tys

useUnderBinder :: P -> [(Int, Int)]
useUnderBinder = expand underBinder [Int, Int]

twoLists :: Macro ([Ty] -> Expr)
macro twoLists tys = \(P (Spread xs)) (P (Spread ys)) ->
  each [ x == y | x <- xs, y <- ys ]
  where
    xs = freshLocals tys
    ys = freshLocals tys

useTwoLists :: P -> P -> [Bool]
useTwoLists = expand twoLists [Int, Int]

readTwice :: Macro ([Ty] -> Expr)
macro readTwice tys = \(P (Spread xs)) -> each [ (x, y) | x <- xs, y <- xs ]
  where xs = freshLocals tys

useReadTwice :: P -> [(Int, Int)]
useReadTwice = expand readTwice [Int, Int]

count :: Macro ([Expr] -> Expr)
macro count es = each [ show e | e <- es ]

inArgument :: Macro ([Ty] -> Expr)
macro inArgument tys = \(P (Spread xs)) -> expand count (each [ x | x <- xs ])
  where xs = freshLocals tys

useInArgument :: P -> [String]
useInArgument = expand inArgument [Int, Int]

mixedList :: Macro ([Ty] -> Expr)
macro mixedList tys = \(P (Spread xs)) -> each [ expand count [x, 1 :: Int] | x <- xs ]
  where xs = freshLocals tys

useMixedList :: P -> [[String]]
useMixedList = expand mixedList [Int, Int]

inStructure :: Macro ([Ty] -> Expr)
macro inStructure tys = \(P (Spread xs)) ->
  (each [ x | x <- xs ], [each [ show x | x <- xs ]])
  where xs = freshLocals tys

useInStructure :: P -> ([Int], [[String]])
useInStructure = expand inStructure [Int, Int]

asFunction :: Macro ([Ty] -> Expr)
macro asFunction tys = \(F (Spread xs)) -> each [ x 1 | x <- xs ]
  where xs = freshLocals tys

useAsFunction :: F -> [Int]
useAsFunction = expand asFunction [Int, Int]

two :: Macro (a -> a -> Expr)
macro two _a _b = ()

pairy :: Macro ((a, a) -> Expr)
macro pairy (_a, _b) = ()

sortVariable :: Macro (Expr -> [Ty] -> Expr)
macro sortVariable e tys = \(P (Spread xs)) ->
  each [ (expand two e x, expand two x e, expand pairy (x, e)) | x <- xs ]
  where xs = freshLocals tys

useSortVariable :: P -> [((), (), ())]
useSortVariable = expand sortVariable True [Int, Int]

applyTo :: Macro (a -> Macro (a -> b) -> b)
macro applyTo v f = expand f v

byMacro :: Macro ([Ty] -> Expr)
macro byMacro tys = \(P (Spread xs)) -> each [ expand applyTo x shown | x <- xs ]
  where xs = freshLocals tys

useByMacro :: P -> [String]
useByMacro = expand byMacro [Int, Int]

constTy :: Macro (Expr -> Ty)
macro constTy _e = [t| Int |]

exprInType :: Macro ([Ty] -> Expr)
macro exprInType tys = \(P (Spread xs)) -> each [ (x :: expand constTy x) | x <- xs ]
  where xs = freshLocals tys

useExprInType :: P -> [Int]
useExprInType = expand exprInType [Int, Int]

data E = E

empty :: Macro (Con -> [Ty] -> Expr)
macro empty C tys = \(C (Spread xs)) -> each [ show (x :: Int) | x <- xs ]
  where xs = freshLocals tys

useEmpty :: E -> [String]
useEmpty = expand empty E []
