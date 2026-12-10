{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- The right side of ':@' is not a tag.
module MetadataNotTag where

import Macrame (Expr, Macro, Ty)

f :: Macro (Expr -> Expr)
macro f x = x

g :: Macro (Ty -> Ty)
macro g t = [t| t |]

variable = expand f (x :@ y)

literal = expand f (x :@ 3)

tuple = expand f (x :@ (a, b))

parenthesised = expand f (x :@ (T a) b)

wildcard = expand f (x :@ _)

chain = expand f (x :@ (A :@ B))

cons = expand f (x :@ (:) a b)

typeVariable :: expand g (a :@ b)
typeVariable = 1

promoted :: expand g (Int :@ 'Opt)
promoted = 1
