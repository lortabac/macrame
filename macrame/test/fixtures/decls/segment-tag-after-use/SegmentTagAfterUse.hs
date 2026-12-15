{-# LANGUAGE TemplateHaskellQuotes #-}

-- A tag of a type declared further down, after another use: a use
-- does not cut a segment.
module SegmentTagAfterUse where

import Macrame

m :: Macro (Var -> Decls)
macro m _x = [d| |]

tagged :: Macro (Expr -> Var -> Decls)
macro tagged _e _x = [d| |]

expand tagged (1 :@ Opt) b

expand m a

data Meta = Opt
