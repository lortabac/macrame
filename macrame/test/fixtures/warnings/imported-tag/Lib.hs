{-# LANGUAGE TemplateHaskellQuotes #-}

-- The import of Tags is used only by a tag in a head.
module Lib (plain, ty) where

import Macrame (Expr, Macro, Ty)
import Tags (Meta (Opt))

plain :: Macro (Expr -> Expr)
macro plain (x :@ Opt) = x
macro plain x = x

ty :: Macro (Ty -> Ty)
macro ty t = [t| t |]
