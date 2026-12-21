{-# LANGUAGE TemplateHaskellQuotes #-}

-- Two lines of one quotation see each other.
module Inside where

import Desc (item)
import Gen
import Language.Haskell.TH (DecsQ)

quoted :: DecsQ
quoted = [d|
    expand record (expand item)
    expand firstField (expand item)
  |]
