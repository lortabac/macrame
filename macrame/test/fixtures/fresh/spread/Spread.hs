{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE ViewPatterns #-}

-- spread of a fresh list: every place that takes one.
module Spread where

import Macrame

data P = P Int Int

data U = U

add :: Int -> Int -> Int
add x y = x + y

-- The three examples: rebuild, call, pass to a macro.
rebuild :: Macro (Var -> Con -> [Ty] -> Decls)
macro rebuild f C tys = [d|
    f (C (Spread xs)) = C (spread xs)
  |]
  where xs = freshLocals tys

copyP :: P -> P
expand rebuild copyP P [Int, Int]

-- An empty list leaves the constructor.
noFields :: U -> U
expand rebuild noFields U []

call :: Macro (Expr -> [Ty] -> Expr)
macro call g tys = \(P (Spread xs)) -> g (spread xs)
  where xs = freshLocals tys

useCall :: P -> Int
useCall = expand call add [Int, Int]

total :: Macro ([Expr] -> Expr)
macro total es = sum [spread es]

toMacro :: Macro ([Ty] -> Expr)
macro toMacro tys = \(P (Spread xs)) -> expand total [spread xs]
  where xs = freshLocals tys

useToMacro :: P -> Int
useToMacro = expand toMacro [Int, Int]

-- With elements on both sides, in code and as a term.
inList :: Macro (Expr -> [Ty] -> Expr)
macro inList e tys = \(P (Spread xs)) -> [e, spread xs, 0]
  where xs = freshLocals tys

useInList :: P -> [Int]
useInList = expand inList 1 [Int, Int]

inTuple :: Macro (Expr -> [Ty] -> Expr)
macro inTuple e tys = \(P (Spread xs)) -> (e, spread xs)
  where xs = freshLocals tys

useInTuple :: P -> (Char, Int, Int)
useInTuple = expand inTuple 'c' [Int, Int]

one :: Macro (Expr -> Expr)
macro one e = e

inTerms :: Macro ([Ty] -> Expr)
macro inTerms tys = \(P (Spread xs)) ->
  (expand one [0, spread xs], expand one (True, spread xs), expand one (P (spread xs)))
  where xs = freshLocals tys

useInTerms :: P -> ([Int], (Bool, Int, Int), P)
useInTerms = expand inTerms [Int, Int]

localAndList :: Macro ([Ty] -> Expr)
macro localAndList tys = \(P (Spread xs)) -> each [ [x, spread xs] | x <- xs ]
  where xs = freshLocals tys

useLocalAndList :: P -> [[Int]]
useLocalAndList = expand localAndList [Int, Int]

operands :: Macro ([Ty] -> Expr)
macro operands tys = \(P (Spread xs)) ->
  [[spread (xs)], [spread [0, spread xs]], [spread (1 : [spread xs])], 2 : [spread xs]]
  where xs = freshLocals tys

useOperands :: P -> [[Int]]
useOperands = expand operands [Int, Int]

-- A generator over [spread xs]: its variable is an Expr.
loopVariable :: Macro ([Ty] -> Expr)
macro loopVariable tys = \(P (Spread xs)) -> each [ expand one y | y <- [0, spread xs] ]
  where xs = freshLocals tys

useLoopVariable :: P -> [Int]
useLoopVariable = expand loopVariable [Int, Int]

-- In a view pattern to the right, a where, a guard, a let.
viewRight :: Macro ([Ty] -> Expr)
macro viewRight tys = \(P (Spread xs)) (add (spread xs) `seq` id -> y) -> y + 0 :: Int
  where xs = freshLocals tys

useViewRight :: P -> Int -> Int
useViewRight = expand viewRight [Int, Int]

inWhere :: Macro (Var -> [Ty] -> Decls)
macro inWhere f tys = [d|
    f (P (Spread xs))
      | add (spread xs) > 0 = r
      | otherwise = let z = add (spread xs) in z
      where r = expand total [spread xs]
  |]
  where xs = freshLocals tys

sumP :: P -> Int
expand inWhere sumP [Int, Int]

-- In every copy of a loop, with a list of its own.
rebuildAll :: Macro (Var -> [Constr] -> Decls)
macro rebuildAll _ [] = [d| |]
macro rebuildAll f (PosCon C tys : cs) = [d|
    f (C (Spread xs)) = C (spread xs)
    expand rebuildAll f cs
  |]
  where xs = freshLocals tys
macro rebuildAll f (RecCon C _ : cs) = [d|
    f v@C{} = v
    expand rebuildAll f cs
  |]

data S = A Int | B Bool Char | E

copyS :: S -> S
expand rebuildAll copyS [PosCon A [Int], PosCon B [Bool, Char], PosCon E []]

data Pos = Pos Con [Ty]

inLoop :: Macro (Var -> [Pos] -> Decls)
macro inLoop f cons = [d|
    each f (C (Spread xs))
      | Pos C tys <- cons
      , let xs = freshLocals tys
      = C (spread xs)
  |]

copyS2 :: S -> S
expand inLoop copyS2 [Pos A [Int], Pos B [Bool, Char], Pos E []]

-- Two lists.
swap :: Macro ([Ty] -> Expr)
macro swap tys = \(P (Spread xs)) (P (Spread ys)) -> (P (spread ys), P (spread xs))
  where
    xs = freshLocals tys
    ys = freshLocals tys

useSwap :: P -> P -> (P, P)
useSwap = expand swap [Int, Int]

-- The body of the macro has a binder: the fresh names are not captured.
under :: Macro ([Expr] -> Expr)
macro under es = \xs -> [xs, spread es]

useUnder :: Macro ([Ty] -> Expr)
macro useUnder tys = \(P (Spread xs)) -> expand under [spread xs]
  where xs = freshLocals tys

underP :: P -> Int -> [Int]
underP = expand useUnder [Int, Int]

-- An argument of a use in a type.
constTy :: Macro ([Expr] -> Ty)
macro constTy _es = [t| Int |]

inType :: Macro ([Ty] -> Expr)
macro inType tys = \(P (Spread xs)) -> (add (spread xs) :: expand constTy [spread xs])
  where xs = freshLocals tys

useInType :: P -> Int
useInType = expand inType [Int, Int]

-- At a sort variable that another term fixes as Expr.
totalOf :: Macro ([a] -> Macro ([a] -> b) -> b)
macro totalOf as f = expand f as

byMacro :: Macro (Expr -> [Ty] -> Expr)
macro byMacro e tys = \(P (Spread xs)) ->
  (expand totalOf [spread xs] total, expand totalOf [spread xs, e] total)
  where xs = freshLocals tys

useByMacro :: P -> (Int, Int)
useByMacro = expand byMacro 5 [Int, Int]

lists :: Macro ([a] -> [a] -> [a])
macro lists as bs = [spread as, spread bs]

nested :: Macro ([[a]] -> [a])
macro nested ass = each [ a | as <- ass, a <- as ]

otherArgument :: Macro ([Expr] -> [Ty] -> Expr)
macro otherArgument es tys = \(P (Spread xs)) -> [spread (expand lists [spread xs] es)]
  where xs = freshLocals tys

useOtherArgument :: P -> [Int]
useOtherArgument = expand otherArgument [5, 6] [Int, Int]

chainTail :: Macro ([Expr] -> [Ty] -> Expr)
macro chainTail es tys = \(P (Spread xs)) ->
  [spread (expand lists (1 : [spread xs]) es)]
  where xs = freshLocals tys

useChainTail :: P -> [Int]
useChainTail = expand chainTail [5, 6] [Int, Int]

inNested :: Macro ([Expr] -> [Ty] -> Expr)
macro inNested es tys = \(P (Spread xs)) -> [spread (expand nested [es, [spread xs]])]
  where xs = freshLocals tys

useInNested :: P -> [Int]
useInNested = expand inNested [5, 6] [Int, Int]
