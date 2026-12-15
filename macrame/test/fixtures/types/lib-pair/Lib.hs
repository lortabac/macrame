{-# LANGUAGE TemplateHaskellQuotes #-}

-- Type macros for another module. twice is not exported.
module Lib (pair, quad) where

import Macrame

pair :: Macro (Ty -> Ty)

macro pair t = [t| (t, t) |]

twice :: Macro (Ty -> Ty)

macro twice t = [t| (t, t) |]

quad :: Macro (Ty -> Ty)

macro quad t = [t| expand twice t |]
