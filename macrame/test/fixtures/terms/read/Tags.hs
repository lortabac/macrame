-- Tags, in a module without macros.
module Tags where

import Macrame (Expr, Str)

data Opt = Opt

data Meta = Key Str | Default Expr
