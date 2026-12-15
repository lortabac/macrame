{-# LANGUAGE TemplateHaskellQuotes #-}

-- A type macro, used in a signature.
module Pair where

import Macrame

pair :: Macro (Ty -> Ty)

macro pair t = [t| (t, t) |]

origin :: expand pair Int
origin = (0, 0)
