{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE ViewPatterns #-}

-- The one form of Spread in a pattern that works, in every place. One
-- macro per case.
module PatternAllowed where

import Macrame

data P = P Int Bool

data Q = Q Char

data R = R Int Bool Char Int

data S = S Int Bool Char

data D = D P

data Box a = Box a Int

data T = T0 | T1 Int | T2 Bool Char

data N = N1 | N2

data Pos = Pos Con [Ty]

class K a where
  k :: a -> Int

-- Alternatives and functions.
alternative :: Macro (Expr -> [Ty] -> Expr)
macro alternative v tys = case v of P (Spread xs) -> 1
  where xs = freshLocals tys

useAlternative :: P -> Int
useAlternative p = expand alternative p [Int, Bool]

lambdaCase :: Macro ([Ty] -> Expr)
macro lambdaCase tys = \case P (Spread xs) -> 1
  where xs = freshLocals tys

useLambdaCase :: P -> Int
useLambdaCase = expand lambdaCase [Int, Bool]

cases :: Macro ([Ty] -> Expr)
macro cases tys = \cases (P (Spread xs)) y -> y
  where xs = freshLocals tys

useCases :: P -> Int -> Int
useCases = expand cases [Int, Bool]

lambda :: Macro ([Ty] -> Expr)
macro lambda tys = \(P (Spread xs)) -> 1
  where xs = freshLocals tys

useLambda :: P -> Int
useLambda = expand lambda [Int, Bool]

equation :: Macro ([Ty] -> Decls)
macro equation tys = [d|
    equationF :: P -> Int
    equationF (P (Spread xs)) = 1
  |]
  where xs = freshLocals tys

expand equation [Int, Bool]

localEquation :: Macro (Expr -> [Ty] -> Expr)
macro localEquation v tys = let g (P (Spread xs)) = 1 in g v
  where xs = freshLocals tys

useLocalEquation :: P -> Int
useLocalEquation p = expand localEquation p [Int, Bool]

instanceMethod :: Macro ([Ty] -> Decls)
macro instanceMethod tys = [d|
    instance K P where
      k (P (Spread xs)) = 1
  |]
  where xs = freshLocals tys

expand instanceMethod [Int, Bool]

classDefault :: Macro ([Ty] -> Decls)
macro classDefault tys = [d|
    class L a where
      l :: a -> P -> Int
      l _ (P (Spread xs)) = 1
  |]
  where xs = freshLocals tys

expand classDefault [Int, Bool]

-- Bindings and statements.
localLet :: Macro (Expr -> [Ty] -> Expr)
macro localLet v tys = let P (Spread xs) = v in 1
  where xs = freshLocals tys

useLocalLet :: P -> Int
useLocalLet p = expand localLet p [Int, Bool]

bangLet :: Macro (Expr -> [Ty] -> Expr)
macro bangLet v tys = let !(P (Spread xs)) = v in 1
  where xs = freshLocals tys

useBangLet :: P -> Int
useBangLet p = expand bangLet p [Int, Bool]

localWhere :: Macro ([Ty] -> Decls)
macro localWhere tys = [d|
    localWhereF :: P -> Int
    localWhereF y = 1
      where P (Spread xs) = y
  |]
  where xs = freshLocals tys

expand localWhere [Int, Bool]

doGenerator :: Macro (Expr -> [Ty] -> Expr)
macro doGenerator v tys = do { P (Spread xs) <- v; pure 1 }
  where xs = freshLocals tys

useDoGenerator :: IO P -> IO Int
useDoGenerator p = expand doGenerator p [Int, Bool]

letStatement :: Macro (Expr -> [Ty] -> Expr)
macro letStatement v tys = do { let { P (Spread xs) = v }; pure 1 }
  where xs = freshLocals tys

useLetStatement :: P -> IO Int
useLetStatement p = expand letStatement p [Int, Bool]

recStatement :: Macro (Expr -> [Ty] -> Expr)
macro recStatement v tys = do { rec { P (Spread xs) <- v }; pure 1 }
  where xs = freshLocals tys

useRecStatement :: IO P -> IO Int
useRecStatement p = expand recStatement p [Int, Bool]

mdoStatement :: Macro (Expr -> [Ty] -> Expr)
macro mdoStatement v tys = mdo { P (Spread xs) <- v; pure 1 }
  where xs = freshLocals tys

useMdoStatement :: IO P -> IO Int
useMdoStatement p = expand mdoStatement p [Int, Bool]

comprehension :: Macro (Expr -> [Ty] -> Expr)
macro comprehension v tys = [ 1 | P (Spread xs) <- v ]
  where xs = freshLocals tys

useComprehension :: [P] -> [Int]
useComprehension p = expand comprehension p [Int, Bool]

patternGuard :: Macro (Expr -> [Ty] -> Expr)
macro patternGuard v tys = case v of { y | P (Spread xs) <- y -> 1 }
  where xs = freshLocals tys

usePatternGuard :: P -> Int
usePatternGuard p = expand patternGuard p [Int, Bool]

-- Inside other patterns, and next to them.
inTuple :: Macro (Expr -> [Ty] -> [Ty] -> Expr)
macro inTuple v tys us = case v of (P (Spread xs), Q (Spread ys)) -> 1
  where
    xs = freshLocals tys
    ys = freshLocals us

useInTuple :: (P, Q) -> Int
useInTuple p = expand inTuple p [Int, Bool] [Char]

amongOthers :: Macro (Expr -> [Ty] -> Expr)
macro amongOthers v tys = case v of R a (Spread xs) _ -> a
  where xs = freshLocals tys

useAmongOthers :: R -> Int
useAmongOthers r = expand amongOthers r [Bool, Char]

twoSpreads :: Macro (Expr -> [Ty] -> [Ty] -> Expr)
macro twoSpreads v tys us = case v of S (Spread xs) (Spread ys) -> 1
  where
    xs = freshLocals tys
    ys = freshLocals us

useTwoSpreads :: S -> Int
useTwoSpreads s = expand twoSpreads s [Int] [Bool, Char]

wordInParentheses :: Macro (Expr -> [Ty] -> Expr)
macro wordInParentheses v tys = case v of P (Spread (xs)) -> 1
  where xs = freshLocals tys

useWordInParentheses :: P -> Int
useWordInParentheses p = expand wordInParentheses p [Int, Bool]

twoParentheses :: Macro (Expr -> [Ty] -> Expr)
macro twoParentheses v tys = case v of P ((Spread xs)) -> 1
  where xs = freshLocals tys

useTwoParentheses :: P -> Int
useTwoParentheses p = expand twoParentheses p [Int, Bool]

typeArgument :: Macro (Expr -> [Ty] -> Expr)
macro typeArgument v tys = case v of Box @_t (Spread xs) -> 1
  where xs = freshLocals tys

useTypeArgument :: Box Bool -> Int
useTypeArgument b = expand typeArgument b [Bool, Int]

-- In loops.
eachAlternative :: Macro (Expr -> [Pos] -> Expr)
macro eachAlternative v cons = case v of
  Each C (Spread xs) | Pos C tys <- cons, let xs = freshLocals tys -> 1

useEachAlternative :: T -> Int
useEachAlternative t =
  expand eachAlternative t [Pos T0 [], Pos T1 [Int], Pos T2 [Bool, Char]]

eachEquation :: Macro ([Pos] -> Decls)
macro eachEquation cons = [d|
    eachEquationF :: T -> Int
    each eachEquationF (C (Spread xs))
      | Pos C tys <- cons, let xs = freshLocals tys = 1
  |]

expand eachEquation [Pos T0 [], Pos T1 [Int], Pos T2 [Bool, Char]]

eachWhere :: Macro ([Con] -> [Ty] -> Decls)
macro eachWhere cs tys = [d|
    eachWhereF :: N -> P -> Int
    each eachWhereF C y | C <- cs = 1
      where P (Spread xs) = y
  |]
  where xs = freshLocals tys

expand eachWhere [N1, N2] [Int, Bool]

generatorList :: Macro ([Ty] -> Expr)
macro generatorList tys = each [ y | y <- [\(P (Spread xs)) -> 1] ]
  where xs = freshLocals tys

useGeneratorList :: [P -> Int]
useGeneratorList = expand generatorList [Int, Bool]

-- In code inside a top-level pattern, and in an argument of a line.
viewFunction :: Macro (Expr -> [Ty] -> Decls)
macro viewFunction v tys = [d|
    viewed :: Int
    D ((\(P (Spread xs)) -> 1) -> viewed) = v
  |]
  where xs = freshLocals tys

expand viewFunction (D (P 1 True)) [Int, Bool]

define :: Macro (Expr -> Decls)
macro define e = [d|
    defined :: P -> Int
    defined = e
  |]

lineArgument :: Macro ([Ty] -> Decls)
macro lineArgument tys = [d|
    expand define (\(P (Spread xs)) -> 1)
  |]
  where xs = freshLocals tys

expand lineArgument [Int, Bool]
