{-# LANGUAGE TemplateHaskellQuotes #-}

-- Two declarations whose field uses read each other: one cycle per
-- declaration, each at its own field.
module ReadEachOther where

import Macrame

f :: Macro (DataDesc -> Ty)
macro f _ = [t| Int |]

data T = T (expand f (expand descOf U))

data U = U (expand f (expand descOf T))
