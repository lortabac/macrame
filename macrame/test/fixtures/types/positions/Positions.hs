{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeFamilies #-}

-- A type use in every ordinary type position.
module Positions where

import Macrame

pair :: Macro (Ty -> Ty)

macro pair t = [t| (t, t) |]

showy :: Macro (Ty -> Ty)

macro showy t = [t| Show t |]

both :: Macro (Ty -> Ty)

macro both t = [t| (Show t, Eq t) |]

-- Fields.
data P = P (expand pair Int) !(expand pair Int)

data R = R {left :: expand pair Int, right :: expand pair Bool}

-- A synonym.
type S = expand pair Int

-- Instance heads.
class C a

instance C (expand pair Int)

data G = G

instance expand showy G where
  show _ = "G"

-- Contexts.
e :: (expand both a) => a -> String
e = show

e2 :: (expand showy a, Eq a) => a -> Bool
e2 x = x == x

class (expand showy a) => D a

-- An annotation.
h :: Int
h = fst ((1, 2) :: expand pair Int)

-- A GADT constructor.
data T a where
  MkT :: expand pair Int -> T Int

-- A type family instance.
type family F a

type instance F Int = expand pair Bool

-- A standalone deriving head.
data W = W (expand pair Int)

deriving instance Show W
