{-# LANGUAGE DataKinds, DerivingVia, GADTs, StandaloneKindSignatures, TypeFamilies, ScopedTypeVariables, ViewPatterns, TemplateHaskellQuotes #-}
-- A stand-in passes GHC's renamer wherever a use can stand.
module StandInPositions where

import Data.Kind (Type)
import Macrame

e :: Macro (Expr -> Exprr)
macro e x = x

t :: Macro (Ty -> Tyy)
macro t a = a

d :: Macro Declss
macro d = [d| |]

-- expressions
p1 x = expand e x
p2 :: Int -> Int
p2 x = y where y = expand e x
p3 = \z -> expand e z
p4 = (expand e 1 `seq`)
p5 = do { expand e 1; pure () } :: Maybe ()
p6 x | expand e x = x | otherwise = x
p7 (expand e id -> n) = n
p8 = [| expand e 1 |]
p9 = case expand e 1 of () -> 1 :: Int
p10 = [d| q = expand e 1 |]
{-# ANN p1 (expand e "p1") #-}

-- types
q1 :: expand t Int -> Int
q1 _ = 1
data Q2 = Q2 (expand t Int)
newtype Q3 = Q3 (expand t Int)
type Q4 = expand t Int
class C a where m1 :: a -> expand t Int
instance C (expand t Int)
q5 = id @(expand t Int)
type Q6 :: expand t Type
data Q6
newtype Q7 = Q7 Int deriving (Show) via (expand t Int)
q8 = \(x :: expand t Int) -> x
data G where G :: expand t Int -> G
type family F a where F Int = expand t Int
{-# SPECIALISE q9 :: expand t Int -> expand t Int #-}
q9 :: a -> a
q9 = id

data T8 = T8 deriving (expand t Int)
q11 :: expand t Int => Int
q11 = 1

-- lines
expand d
q10 = [d| expand d |]
