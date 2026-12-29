{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spreads of names in a context: constraint variables, and a class
-- with no parameters.
module NamesInContext where

import Data.Kind (Constraint)
import Macrame

data Dict (c :: Constraint) where
  Dict :: c => Dict c

class Ready

vars :: Macro (Var -> [Var] -> Ty -> Decls)
macro vars f cs t = [d|
    f :: (Show a, spread cs) => a -> t
    f _ = Dict
  |]

varsAlone :: Macro (Var -> [Var] -> Ty -> Decls)
macro varsAlone f cs t = [d|
    f :: spread cs => t
    f = Dict
  |]

cons :: Macro (Var -> [Con] -> Decls)
macro cons f cs = [d|
    f :: (Show a, spread cs) => a -> String
    f = show
  |]

consAlone :: Macro (Var -> [Con] -> Decls)
macro consAlone f cs = [d|
    f :: spread cs => Dict Ready
    f = Dict
  |]

expand vars v1 [c] (type (Dict c))

expand varsAlone v2 [c, d] (type (Dict (c, d)))

expand cons c1 [Ready]

expand consAlone c2 [Ready]
