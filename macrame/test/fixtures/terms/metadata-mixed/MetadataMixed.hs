{-# LANGUAGE TemplateHaskellQuotes #-}

-- ':@' mixed with other operators in one chain.
module MetadataMixed where

import Macrame (Expr, Macro, Ty)

f :: Macro (Expr -> Expr)
macro f x = x

g :: Macro (Ty -> Ty)
macro g t = [t| t |]

cons = expand f (a :@ T : xs)

plus = expand f (a + b :@ T)

typeCons :: expand g (Int :@ T : xs)
typeCons = 1

lambda = expand f (\y -> y && z :@ T)

nested = expand f (expand f (p || q :@ T))
