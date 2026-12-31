{-# LANGUAGE ParallelListComp #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TransformListComp #-}
{-# LANGUAGE ViewPatterns #-}

-- Reads outside the scope of the pattern that binds the list.
module ScopeOutside where

import Macrame

data P = P Int Int

pick :: [String] -> Int -> Int
pick ss n = length ss + n

otherBranch :: Macro ([Ty] -> Expr)
macro otherBranch tys = \v -> case v of
  Left (P (Spread xs)) -> []
  Right _ -> each [ show x | x <- xs ]
  where xs = freshLocals tys

otherEquation :: Macro (Var -> [Ty] -> Decls)
macro otherEquation f tys = [d|
    f 0 (P (Spread xs)) = []
    f _ _ = each [ show x | x <- xs ]
  |]
  where xs = freshLocals tys

outsideLambda :: Macro ([Ty] -> Expr)
macro outsideLambda tys = (\(P (Spread xs)) -> 0, each [ show x | x <- xs ])
  where xs = freshLocals tys

earlierStatement :: Macro ([Ty] -> Expr)
macro earlierStatement tys = \v ->
  do { print (each [ show x | x <- xs ]); P (Spread xs) <- v; pure () }
  where xs = freshLocals tys

ownStatement :: Macro ([Ty] -> Expr)
macro ownStatement tys = \v -> do { P (Spread xs) <- v (each [ show x | x <- xs ]); pure () }
  where xs = freshLocals tys

viewLeft :: Macro ([Ty] -> Expr)
macro viewLeft tys = \(pick (each [ show x | x <- xs ]) -> y, P (Spread xs)) -> y
  where xs = freshLocals tys

earlierQualifier :: Macro ([Ty] -> Expr)
macro earlierQualifier tys = \v -> [ y | y <- each [ show x | x <- xs ], P (Spread xs) <- v ]
  where xs = freshLocals tys

twoReads :: Macro ([Ty] -> Expr)
macro twoReads tys =
  (each [ show x | x <- xs ], \(P (Spread xs)) -> 0, each [ show x | x <- xs ])
  where xs = freshLocals tys

letView :: Macro ([Ty] -> Expr)
macro letView tys = \v w ->
  let { P (Spread xs) = v; (pick (each [ show x | x <- xs ]) -> y) = w } in y
  where xs = freshLocals tys

whereView :: Macro (Var -> [Ty] -> Decls)
macro whereView f tys = [d|
    f v w = y
      where
        P (Spread xs) = v
        (pick (each [ show x | x <- xs ]) -> y) = w
  |]
  where xs = freshLocals tys

recView :: Macro ([Ty] -> Expr)
macro recView tys = \v w ->
  do { rec { P (Spread xs) <- v; (pick (each [ show x | x <- xs ]) -> y) <- w }; pure y }
  where xs = freshLocals tys

mdoView :: Macro ([Ty] -> Expr)
macro mdoView tys = \v w ->
  mdo { P (Spread xs) <- v; (pick (each [ show x | x <- xs ]) -> y) <- w; pure y }
  where xs = freshLocals tys

recLetView :: Macro ([Ty] -> Expr)
macro recLetView tys = \v w -> do
  rec { P (Spread xs) <- v; let { (pick (each [ show x | x <- xs ]) -> y) = w } }
  pure y
  where xs = freshLocals tys

mdoAfterLet :: Macro ([Ty] -> Expr)
macro mdoAfterLet tys = \v w ->
  mdo { let { P (Spread xs) = v }; (pick (each [ show x | x <- xs ]) -> y) <- w; pure y }
  where xs = freshLocals tys

mdoRecView :: Macro ([Ty] -> Expr)
macro mdoRecView tys = \v w ->
  mdo { P (Spread xs) <- v; rec { (pick (each [ show x | x <- xs ]) -> y) <- w }; pure y }
  where xs = freshLocals tys

letViewLeft :: Macro ([Ty] -> Expr)
macro letViewLeft tys = \v ->
  let (pick (each [ show x | x <- xs ]) -> y, P (Spread xs)) = v in y
  where xs = freshLocals tys

letViewLambda :: Macro ([Ty] -> Expr)
macro letViewLambda tys = \v w ->
  let { P (Spread xs) = v; ((\z -> pick z (each [ show x | x <- xs ])) -> y) = w } in y
  where xs = freshLocals tys

transformUsing :: Macro ([Ty] -> Expr)
macro transformUsing tys = \vs ->
  [ () | P (Spread xs) <- vs, then drop (length (each [ show x | x <- xs ])) ]
  where xs = freshLocals tys

parallelOther :: Macro ([Ty] -> Expr)
macro parallelOther tys = \vs -> [ y | P (Spread xs) <- vs | y <- each [ show x | x <- xs ] ]
  where xs = freshLocals tys

letBodyOnly :: Macro ([Ty] -> Expr)
macro letBodyOnly tys = \v -> (each [ show x | x <- xs ], let P (Spread xs) = v in 1)
  where xs = freshLocals tys

ownGuard :: Macro (Var -> [Ty] -> Decls)
macro ownGuard f tys = [d|
    f v | null (each [ show x | x <- xs ]) = 1
        | P (Spread xs) <- v = 2
  |]
  where xs = freshLocals tys

whereNotGuard :: Macro (Var -> [Ty] -> Decls)
macro whereNotGuard f tys = [d|
    f v | P (Spread xs) <- v = r
      where r = each [ show x | x <- xs ]
  |]
  where xs = freshLocals tys
