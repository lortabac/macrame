{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- A binder of forall takes the name that was given.
module ForallBinder where

import Macrame

poly :: Macro (Var -> Ty -> Ty)

macro poly v t = [t| forall v. v -> t |]

k :: expand poly b Int
k _ = 0
