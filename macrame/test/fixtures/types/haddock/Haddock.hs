{-# LANGUAGE TemplateHaskellQuotes #-}

-- Docs next to a type use stay.
module Haddock where

import Macrame

pair :: Macro (Ty -> Ty)

macro pair t = [t| (t, t) |]

data R = R
  { -- | The left part.
    left :: expand pair Int
  }

-- | Takes a pair.
f ::
  expand pair Int ->
  -- ^ The pair.
  Int
  -- ^ The first part.
f = fst
