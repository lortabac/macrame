{-# LANGUAGE QuasiQuotes #-}

-- The text of a quasi-quote is never read: the expand in it stays.
module QuasiQuote where

import Macrame
import StrQuoter (str)

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

s :: String
s = [str|expand swap (1, 2)|]

t :: (Char, Char)
t = expand swap ('a', 'b')
