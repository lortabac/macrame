-- The test plugin adds 'data Gen = Gen' after the plugin ran, so the
-- plugin can't see it, but GHC can.
module SuspendedUnseen where

import Macrame (Expr, Macro)

m :: Macro (Gen -> Expr)
macro m _x = 1
