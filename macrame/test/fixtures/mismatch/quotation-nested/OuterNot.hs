{-# LANGUAGE TemplateHaskell #-}

-- A use in the outer quotation doesn't see the lines of an inner one.
module OuterNot where

import Desc (item)
import Gen
import Language.Haskell.TH (DecsQ)

quoted :: DecsQ
quoted = [d|
    g = expand fieldFn (expand item)
    h = $([d| expand record (expand item) |] >> [| () |])
  |]
