-- | Macros for Haskell, as a GHC plugin.
--
-- Turn it on with @-fplugin=Macrame@ and import the sorts from here
-- to write macro signatures.
--
-- Shared shapes for descriptions are in "Macrame.Shapes".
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

    -- * Descriptions
    descOf,
    DataDesc (..),
  )
where

import Macrame.Internal.Plugin (plugin)
import Macrame.Internal.Sorts

-- | The description of a data type: @expand descOf T@ gives
-- @DataDesc T [...]@, with one 'Constr' per constructor of @T@.
--
-- @T@ must be a @data@ or @newtype@ declared in the module being
-- compiled, with no type parameters. The macro has no clauses: the
-- plugin reads the declaration instead.
descOf :: Macro (Con -> DataDesc)
descOf = Macro
