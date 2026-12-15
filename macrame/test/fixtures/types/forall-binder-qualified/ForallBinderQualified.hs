{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- A qualified name can't be a binder.
module ForallBinderQualified where

import Macrame
import Prelude qualified as M

poly :: Macro (Var -> Ty -> Ty)

macro poly v t = [t| forall v. v -> t |]

k :: expand poly M.id M.Int
k _ = 0
