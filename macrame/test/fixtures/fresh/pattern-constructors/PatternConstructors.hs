-- The constructor of a pattern with a Spread: plain, qualified, a head
-- variable or a placeholder.
module PatternConstructors where

import Data.Functor.Identity qualified as I
import Macrame

data P = P Int Bool

data Point = Point Int Bool

data Pos = Pos Con [Ty]

fixed :: Macro ([Ty] -> Expr)
macro fixed tys = \(P (Spread xs)) -> 1
  where xs = freshLocals tys

useFixed :: P -> Int
useFixed = expand fixed [Int, Bool]

qualified_ :: Macro ([Ty] -> Expr)
macro qualified_ tys = \(I.Identity (Spread xs)) -> 1
  where xs = freshLocals tys

useQualified :: I.Identity Int -> Int
useQualified = expand qualified_ [Int]

variable :: Macro (Pos -> Expr)
macro variable (Pos C tys) = \(C (Spread xs)) -> 1
  where xs = freshLocals tys

useVariable :: P -> Int
useVariable = expand variable (Pos P [Int, Bool])

qualifiedArgument :: I.Identity Int -> Int
qualifiedArgument = expand variable (Pos I.Identity [Int])

placeholder :: Macro (Var -> [Ty] -> Expr)
macro placeholder name tys = \(K (Spread xs)) -> 1
  where
    K = capitalize name
    xs = freshLocals tys

usePlaceholder :: Point -> Int
usePlaceholder = expand placeholder point [Int, Bool]
