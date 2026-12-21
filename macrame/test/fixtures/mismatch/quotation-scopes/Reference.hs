{-# LANGUAGE TemplateHaskellQuotes #-}

-- A quoted line sees the lines of the module.
module Reference where

import Desc (item)
import Gen
import Language.Haskell.TH (DecsQ)

expand record (expand item)

quoted :: DecsQ
quoted = [d| expand firstField (expand item) |]
