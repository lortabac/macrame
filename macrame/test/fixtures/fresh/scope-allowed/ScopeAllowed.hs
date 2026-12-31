{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ParallelListComp #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TransformListComp #-}
{-# LANGUAGE ViewPatterns #-}

-- Reads inside the scope of the pattern that binds the list.
module ScopeAllowed where

import GHC.Exts (sortWith)
import Macrame

data P = P Int Int

data Q = Q Int

data S = A Int | B Int Bool

data T = T {field :: Int}

data Pos = Pos Con [Ty]

pick :: [String] -> Int -> Int
pick ss n = length ss + n

alternative :: Macro ([Ty] -> Expr)
macro alternative tys =
  \v -> case v of P (Spread xs) -> each [ show x | x <- xs ]
  where xs = freshLocals tys

useAlternative :: P -> [String]
useAlternative = expand alternative [Int, Int]

lambdaCase :: Macro ([Ty] -> Expr)
macro lambdaCase tys =
  \case P (Spread xs) -> each [ show x | x <- xs ]
  where xs = freshLocals tys

useLambdaCase :: P -> [String]
useLambdaCase = expand lambdaCase [Int, Int]

lambda :: Macro ([Ty] -> Expr)
macro lambda tys =
  \(P (Spread xs)) -> each [ show x | x <- xs ]
  where xs = freshLocals tys

useLambda :: P -> [String]
useLambda = expand lambda [Int, Int]

equation :: Macro (Var -> [Ty] -> Decls)
macro equation f tys = [d|
    f (P (Spread xs)) = each [ show x | x <- xs ]
  |]
  where xs = freshLocals tys

useEquation :: P -> [String]
expand equation useEquation [Int, Int]

guard :: Macro (Var -> [Ty] -> Decls)
macro guard f tys = [d|
    f (P (Spread xs)) | null (each [ show x | x <- xs ]) = []
                      | otherwise = each [ show x | x <- xs ]
  |]
  where xs = freshLocals tys

useGuard :: P -> [String]
expand guard useGuard [Int, Int]

whereBlock :: Macro (Var -> [Ty] -> Decls)
macro whereBlock f tys = [d|
    f (P (Spread xs)) = r
      where r = each [ show x | x <- xs ]
  |]
  where xs = freshLocals tys

useWhereBlock :: P -> [String]
expand whereBlock useWhereBlock [Int, Int]

letBody :: Macro ([Ty] -> Expr)
macro letBody tys =
  \(P (Spread xs)) -> let r = each [ show x | x <- xs ] in r ++ each [ show x | x <- xs ]
  where xs = freshLocals tys

useLetBody :: P -> [String]
useLetBody = expand letBody [Int, Int]

letPattern :: Macro ([Ty] -> Expr)
macro letPattern tys =
  \v -> let P (Spread xs) = v in each [ show x | x <- xs ]
  where xs = freshLocals tys

useLetPattern :: P -> [String]
useLetPattern = expand letPattern [Int, Int]

letGroup :: Macro ([Ty] -> Expr)
macro letGroup tys =
  \v -> let { r = each [ show x | x <- xs ]; P (Spread xs) = v } in r :: [String]
  where xs = freshLocals tys

useLetGroup :: P -> [String]
useLetGroup = expand letGroup [Int, Int]

letOwnRight :: Macro ([Ty] -> Expr)
macro letOwnRight tys =
  \v -> let (P (Spread xs), (pick (each [ show x | x <- xs ]) -> y)) = v in (y :: Int)
  where xs = freshLocals tys

useLetOwnRight :: (P, Int) -> Int
useLetOwnRight = expand letOwnRight [Int, Int]

wherePattern :: Macro (Var -> [Ty] -> Decls)
macro wherePattern f tys = [d|
    f v = each [ show x | x <- xs ]
      where P (Spread xs) = v
  |]
  where xs = freshLocals tys

useWherePattern :: P -> [String]
expand wherePattern useWherePattern [Int, Int]

whereOuterList :: Macro (Var -> [Ty] -> Decls)
macro whereOuterList f tys = [d|
    f (P (Spread xs)) w = y
      where (pick (each [ show x | x <- xs ]) -> y) = w
  |]
  where xs = freshLocals tys

useWhereOuterList :: P -> Int -> Int
expand whereOuterList useWhereOuterList [Int, Int]

viewOwnLet :: Macro ([Ty] -> Expr)
macro viewOwnLet tys =
  \v -> let ((\u -> let P (Spread xs) = u in each [ x | x <- xs ]) -> ys) = v in ys :: [Int]
  where xs = freshLocals tys

useViewOwnLet :: P -> [Int]
useViewOwnLet = expand viewOwnLet [Int, Int]

doBind :: Macro ([Ty] -> Expr)
macro doBind tys =
  \v -> do { P (Spread xs) <- v; pure (each [ show x | x <- xs ]) }
  where xs = freshLocals tys

useDoBind :: Maybe P -> Maybe [String]
useDoBind = expand doBind [Int, Int]

doLet :: Macro ([Ty] -> Expr)
macro doLet tys =
  \v -> do { u <- v; let { P (Spread xs) = u }; pure (each [ show x | x <- xs ]) }
  where xs = freshLocals tys

useDoLet :: Maybe P -> Maybe [String]
useDoLet = expand doLet [Int, Int]

recStatement :: Macro ([Ty] -> Expr)
macro recStatement tys =
  \v -> do
    rec { r <- pure (each [ show x | x <- xs ]); P (Spread xs) <- v }
    pure (r ++ each [ show x | x <- xs ])
  where xs = freshLocals tys

useRecStatement :: Maybe P -> Maybe [String]
useRecStatement = expand recStatement [Int, Int]

mdoStatement :: Macro ([Ty] -> Expr)
macro mdoStatement tys =
  \v -> mdo { r <- pure (each [ show x | x <- xs ]); P (Spread xs) <- v; pure (r :: [String]) }
  where xs = freshLocals tys

useMdoStatement :: Maybe P -> Maybe [String]
useMdoStatement = expand mdoStatement [Int, Int]

-- The list is bound outside the rec block.
doRecLater :: Macro ([Ty] -> Expr)
macro doRecLater tys = \v w ->
  do { P (Spread xs) <- v; rec { (pick (each [ show x | x <- xs ]) -> y) <- w }; pure y }
  where xs = freshLocals tys

useDoRecLater :: Maybe P -> Maybe Int -> Maybe Int
useDoRecLater = expand doRecLater [Int, Int]

-- The list is bound outside the mdo.
doMdoLater :: Macro ([Ty] -> Expr)
macro doMdoLater tys = \v w ->
  do { P (Spread xs) <- v; mdo { (pick (each [ show x | x <- xs ]) -> y) <- w; pure y } }
  where xs = freshLocals tys

useDoMdoLater :: Maybe P -> Maybe Int -> Maybe Int
useDoMdoLater = expand doMdoLater [Int, Int]

-- The view pattern is an argument of h, not the pattern of a binding.
mdoLetView :: Macro ([Ty] -> Expr)
macro mdoLetView tys = \v -> mdo
  P (Spread xs) <- v
  let h (pick (each [ show x | x <- xs ]) -> y) = y
  pure (h 1)
  where xs = freshLocals tys

useMdoLetView :: Maybe P -> Maybe Int
useMdoLetView = expand mdoLetView [Int, Int]

comprehension :: Macro ([Ty] -> Expr)
macro comprehension tys =
  \vs -> [ each [ show x | x <- xs ] | P (Spread xs) <- vs ]
  where xs = freshLocals tys

useComprehension :: [P] -> [[String]]
useComprehension = expand comprehension [Int, Int]

parallelComprehension :: Macro ([Ty] -> Expr)
macro parallelComprehension tys =
  \vs -> [ (n, each [ show x | x <- xs ]) | P (Spread xs) <- vs | n <- [1 ..] ]
  where xs = freshLocals tys

useParallelComprehension :: [P] -> [(Int, [String])]
useParallelComprehension = expand parallelComprehension [Int, Int]

parallelSecond :: Macro ([Ty] -> Expr)
macro parallelSecond tys =
  \vs -> [ (n, each [ show x | x <- xs ]) | n <- [1 ..] | P (Spread xs) <- vs ]
  where xs = freshLocals tys

useParallelSecond :: [P] -> [(Int, [String])]
useParallelSecond = expand parallelSecond [Int, Int]

patternGuard :: Macro (Var -> [Ty] -> Decls)
macro patternGuard f tys = [d|
    f v | P (Spread xs) <- v = each [ show x | x <- xs ]
  |]
  where xs = freshLocals tys

usePatternGuard :: P -> [String]
expand patternGuard usePatternGuard [Int, Int]

transformBy :: Macro ([Ty] -> Expr)
macro transformBy tys =
  \vs -> [ each [ show x | x <- xs ] | P (Spread xs) <- vs, then sortWith by (length (each [ show x | x <- xs ])) ]
  where xs = freshLocals tys

useTransformBy :: [P] -> [[String]]
useTransformBy = expand transformBy [Int, Int]

viewRight :: Macro ([Ty] -> Expr)
macro viewRight tys =
  \(P (Spread xs), (pick (each [ show x | x <- xs ]) -> y)) -> y :: Int
  where xs = freshLocals tys

useViewRight :: (P, Int) -> Int
useViewRight = expand viewRight [Int, Int]

laterArgument :: Macro (Var -> [Ty] -> Decls)
macro laterArgument f tys = [d|
    f (P (Spread xs)) (pick (each [ show x | x <- xs ]) -> y) = y
  |]
  where xs = freshLocals tys

useLaterArgument :: P -> Int -> Int
expand laterArgument useLaterArgument [Int, Int]

loopLet :: Macro (Var -> [Pos] -> Decls)
macro loopLet f cons = [d|
    each f (C (Spread xs)) | Pos C tys <- cons, let xs = freshLocals tys = each [ show x | x <- xs ]
  |]

useLoopLet :: P -> [String]
expand loopLet useLoopLet [Pos P [Int, Int]]

eachAlternative :: Macro ([Pos] -> Expr)
macro eachAlternative cons = \v -> case v of
  Each C (Spread xs) | Pos C tys <- cons, let xs = freshLocals tys -> each [ show x | x <- xs ]

useEachAlternative :: S -> [String]
useEachAlternative = expand eachAlternative [Pos A [Int], Pos B [Int, Bool]]

sharedWhere :: Macro ([Ty] -> [Expr] -> Expr)
macro sharedWhere tys ns =
  each [ (\(P (Spread xs)) -> n : each [ show x | x <- xs ]) | n <- ns ]
  where xs = freshLocals tys

useSharedWhere :: [P -> [String]]
useSharedWhere = expand sharedWhere [Int, Int] ["a", "b"]

loopInWhere :: Macro (Var -> [Ty] -> Decls)
macro loopInWhere f tys = [d|
    f (Q (Spread xs)) = g
      where
        g :: [Int]
        g = r 0
        r :: Int -> [Int]
        each r n | x <- xs = [x + n]
  |]
  where xs = freshLocals tys

useLoopInWhere :: Q -> [Int]
expand loopInWhere useLoopInWhere [Int]

recordWildcard :: Macro ([Ty] -> Expr)
macro recordWildcard tys =
  \(P (Spread xs)) T {..} -> show field : each [ show x | x <- xs ]
  where xs = freshLocals tys

useRecordWildcard :: P -> T -> [String]
useRecordWildcard = expand recordWildcard [Int, Int]
