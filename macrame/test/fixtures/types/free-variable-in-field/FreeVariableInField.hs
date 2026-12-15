{-# LANGUAGE TemplateHaskellQuotes #-}

-- The env of the body is a free variable here. GHC reports it at the
-- use.
module FreeVariableInField where

import Macrame

withEnv :: Macro (Ty -> Ty)

macro withEnv t = [t| env -> t |]

data P = P (expand withEnv Int)
