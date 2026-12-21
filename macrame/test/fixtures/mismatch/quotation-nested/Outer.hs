{-# LANGUAGE TemplateHaskell #-}

-- A use in an inner quotation sees the lines of the outer one.
module Outer where

import Desc (item)
import Gen
import Language.Haskell.TH (DecsQ)

quoted :: DecsQ
quoted = [d|
    expand record (expand item)
    h = $([d| expand firstField (expand item) |] >> [| () |])
  |]
