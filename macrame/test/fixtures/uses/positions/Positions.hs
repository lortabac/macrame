{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE ViewPatterns #-}

-- A use in each place that is not a usual expression or type.
module Positions where

import Data.Kind (Type)
import Data.Monoid (Sum (..))
import Macrame

pair :: Macro (Ty -> Ty)
macro pair t = [t| (t, t) |]

star :: Macro Ty
macro star = [t| Type |]

showClass :: Macro Ty
macro showClass = [t| Show |]

sumOf :: Macro (Ty -> Ty)
macro sumOf t = [t| Sum t |]

-- A type in a pattern.
firstOf :: (Int, Int) -> Int
firstOf = \(p :: expand pair Int) -> fst p

secondOf :: (Int, Int) -> Int
secondOf (p :: expand pair Int) = snd p

added :: (Int, Int) -> Int
added q = case q of
  (p :: expand pair Int) -> fst p + snd p

-- The expression of a view pattern.
next :: Int -> Int
next (expand plus 1 -> n) = n

-- A deriving clause and via types.
data D = D deriving (expand showClass)

newtype Total = Total Int
  deriving (Semigroup, Monoid) via (expand sumOf Int)

newtype Count = Count Int

deriving via (expand sumOf Int) instance Semigroup Count

-- Kind signatures.
type Pair :: expand star -> expand star
data Pair a = Pair a a

data Box (a :: expand star) = Box a

data Wrap :: expand star -> Type where
  Wrap :: a -> Wrap a

-- Type applications, in an expression and in a type.
parsed :: (Int, Int)
parsed = read @(expand pair Int) "(1,2)"

type Tag :: forall k. k -> Type
data Tag a = Tag

tag :: Tag @(expand star) Int
tag = Tag

-- Defined after its use.
plus :: Macro (Expr -> Expr)
macro plus k = \x -> x + k
