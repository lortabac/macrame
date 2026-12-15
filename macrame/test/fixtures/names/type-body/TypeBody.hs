{-# LANGUAGE TemplateHaskellQuotes #-}

-- Placeholders in type bodies: a type constructor and a type variable.
module TypeBody where

import Macrame

data Box a = Box a

boxed :: Macro (Var -> Ty)
macro boxed n = [t| Name Int |]
  where Name = capitalize n

b :: expand boxed box
b = Box 1

poly :: Macro (Var -> Ty)
macro poly n = [t| forall v. v -> v |]
  where v = n

i :: expand poly a
i x = x
