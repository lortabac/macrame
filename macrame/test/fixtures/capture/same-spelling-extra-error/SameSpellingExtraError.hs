{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

-- Extra errors that stay: nothing captures the last x or total of these
-- bodies. But GHC doesn't say where a local variable is written if a
-- splice makes it, a record wildcard uses it, or it is a pun of a head
-- variable or a placeholder. So it could be that name.
module SameSpellingExtraError where

import Language.Haskell.TH (mkName, varE)
import Macrame

newtype T = T {total :: Int}

x :: Int
x = 99

spliced :: Macro (Expr -> Expr)
macro spliced z = (\x -> $(varE (mkName "x"))) z + x

wild :: Macro (Expr -> Expr)
macro wild t = ((\total -> T {..}) 1, total t)

pun :: Macro (Var -> Expr -> Expr)
macro pun v t = ((\v -> T {b}) 1, total t)
  where b = "total"

s :: Int
s = expand spliced 1

w :: T -> (T, Int)
w t = expand wild t

p :: T -> (T, Int)
p t = expand pun total t
