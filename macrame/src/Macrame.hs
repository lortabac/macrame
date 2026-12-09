-- | Macros for Haskell, as a GHC plugin.
--
-- Turn it on with @-fplugin=Macrame@ and import the sorts from here
-- to write macro signatures.
module Macrame
  ( -- * Plugin
    plugin,

    -- * Sorts

    -- | Sorts are monokinded: see Note [Monokinded sorts] in
    -- "Macrame.Internal.Sorts".
    Macro,
    Expr,
    Ty,
    Var,
    Con,
    Str,
    Decls,
    (:::),

    -- * Repetition
    Field,
    Constr (..),
  )
where

import Macrame.Internal.Plugin (plugin)
import Macrame.Internal.Sorts
