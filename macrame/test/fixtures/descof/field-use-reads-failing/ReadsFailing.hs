{-# LANGUAGE TemplateHaskellQuotes #-}

-- T's field use reads U, whose own field use fails. U's error shows twice:
-- at U's field, and at T's field, where U is read.
module ReadsFailing where

import Macrame

data Shape = Circle Ty | Square Ty

area :: Macro (Shape -> Ty)
macro area (Circle r) = [t| r |]

g :: Macro (DataDesc -> Ty)
macro g _ = [t| Int |]

data T = T (expand g (expand descOf U))

data U = U (expand area (Square Int))
