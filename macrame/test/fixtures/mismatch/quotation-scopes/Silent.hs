{-# LANGUAGE TemplateHaskellQuotes #-}

-- The field id is its quotation's: the top-level use and the other
-- quotation see Prelude's id.
module Silent where

import Desc (item)
import Gen
import Language.Haskell.TH (DecsQ)

quoted :: DecsQ
quoted = [d| expand record (expand item) |]

other :: DecsQ
other = [d| g = expand fieldFn (expand item) |]

firstFn :: Int -> Int
firstFn = expand fieldFn (expand item)
