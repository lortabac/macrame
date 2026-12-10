{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeOperators #-}

-- Uses whose arguments read without errors. The spec test "terms: the
-- plugin reads uses" checks how they read. GHC reports the uses, which
-- stay in the code.
module Read where

import Macrame (Expr, Macro, Ty)
import Tags (Meta (..), Opt (..))
import qualified Tags as T

data Local = Local | Named Expr

f :: Macro (Expr -> Expr)
macro f x = x

g :: Macro (Ty -> Ty)
macro g t = [t| t |]

x, y, z, v :: Int
x = 1
y = 2
z = 3
v = 4

local = expand f (x :@ Local)

imported = expand f (x :@ Opt)

qualified = expand f (x :@ T.Opt)

fields = expand f (x :@ Key "a" :@ Default (-1))

list = expand f [y :@ Local, z]

tuple = expand f (y :@ Opt, z :@ Named 1)

annotated = expand f (y :@ Opt :: Int)

lambda = expand f (\w -> w :@ Opt)

operand = expand f ((v :@ Opt) + 1)

signature :: expand g (Int :@ Opt)
signature = 1

nested = expand f (expand f (x :@ Opt))

typeForm = expand f (type (Maybe Int))

cons = expand f (x : y : [])
