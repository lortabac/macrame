{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}

-- Records Lib does not export, in every place a field can be.
module Lib (mkP, both, getLabel, relabel, sizeOf) where

import Macrame (Expr, Macro)

data P = P {size :: Int, label :: String}

data Q = Q {size :: Int}

mkP :: Macro (Expr -> Expr)
macro mkP n = P {size = n, label = "p"}

-- Two records with one label, in one clause.
both :: Macro (Expr -> Expr)
macro both n = (P {size = n, label = ""}, Q {size = n})

getLabel :: Macro (Expr -> Expr)
macro getLabel p = label p

relabel :: Macro (Expr -> Expr)
macro relabel p = p {label = "new"}

sizeOf :: Macro (Expr -> Expr)
macro sizeOf p = case p of P {size} -> size
