-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- The field is not in scope here: GHC finds no HasField instance.
module App (d) where

-- In scope so that GHC's message names it plainly.
import GHC.Records (HasField)
import Lib (R, dotted)

d :: R -> Int
d r = expand dotted r
