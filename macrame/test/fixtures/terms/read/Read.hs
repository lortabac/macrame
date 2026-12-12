{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeOperators #-}

-- Uses whose arguments read without errors. The spec test "terms: the
-- plugin reads uses" checks how they read. The dump shows them erased.
--
-- The tag imports are used only by macros; marking them used is the
-- warnings bookkeeping task (T22), hence -Wno-unused-imports.
module Read where

import Macrame (Expr, Macro, Ty)
import Tags (Meta (..), Opt (..))
import qualified Tags as T

data Local = Local | Named Expr

f :: Macro (Expr -> Expr)
macro f x = x

g :: Macro (Ty -> Ty)
macro g t = [t| t |]

drop1 :: Macro (Expr -> Expr)
macro drop1 _x = 0

x, y, z, v :: Int
x = 1
y = 2
z = 3
v = 4

local :: Int
local = expand f (x :@ Local)

imported :: Int
imported = expand f (x :@ Opt)

qualified :: Int
qualified = expand f (x :@ T.Opt)

fields :: Int
fields = expand f (x :@ Key "a" :@ Default (-1))

list :: [Int]
list = expand f [y :@ Local, z]

tuple :: (Int, Int)
tuple = expand f (y :@ Opt, z :@ Named 1)

annotated :: Int
annotated = expand f (y :@ Opt :: Int)

lambda :: Int -> Int
lambda = expand f (\w -> w :@ Opt)

operand :: Int
operand = expand f ((v :@ Opt) + 1)

signature :: expand g (Int :@ Opt)
signature = 1

nested :: Int
nested = expand f (expand f (x :@ Opt))

typeForm :: Int
typeForm = expand drop1 (type (Maybe Int))

cons :: [Int]
cons = expand f (x : y : [])
