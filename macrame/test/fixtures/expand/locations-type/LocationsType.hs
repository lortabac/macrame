{-# LANGUAGE TemplateHaskellQuotes #-}

-- A type body's code is at the use too.
module LocationsType where

import Macrame (Macro, Ty)

badT :: Macro Ty
macro badT = [t| Maybe Maybe |]

x :: expand badT
x = Nothing
