{-# LANGUAGE StandaloneKindSignatures #-}

-- | The sorts that macro signatures are written with.
-- They only exist at the type level: no value of them is ever built.
module Macrame.Internal.Sorts
  ( -- * Sorts
    Macro (..),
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
    DataDesc (..),

    -- * Stand-ins
    SuspendedMacroUse,
    suspendedMacroUse,
  )
where

import Data.Kind (Type)

{- Note [Monokinded sorts]

The package uses GHC2021, which turns on PolyKinds. Without a kind
signature, Macro would get the kind forall k. k -> Type, and the stub
type the plugin builds would carry hidden kind arguments. The plugin
gets the signature of an imported macro from the type of its stub.
That type must equal the sort written in the signature. With hidden
kind arguments it doesn't, and Haddock would show kind variables too.
So every sort that takes arguments has a standalone kind signature
with plain Type.
-}

-- | The name of a macro with the signature @sig@.
--
-- See Note [Monokinded sorts].
type Macro :: Type -> Type
data Macro sig
  = -- | Only for the stub @name = Macro@ the plugin adds for each
    -- macro. User code never sees it.
    Macro

-- | An expression.
data Expr

-- | A type.
data Ty

-- | A lowercase identifier. Not an operator.
data Var

-- | An uppercase identifier. Not an operator.
data Con

-- | A string literal.
data Str

-- | The result of a declaration macro.
data Decls

-- | An annotated term @e :: T@, with @e@ of sort @a@ and @T@ of sort @b@.
--
-- See Note [Monokinded sorts].
type (:::) :: Type -> Type -> Type
data a ::: b

-- | A record field: its name and its type.
type Field = Var ::: Ty

-- | A data constructor, positional or with record fields, as a
-- macro takes it apart.
data Constr
  = -- | Positional fields: @C T1 T2@.
    PosCon Con [Ty]
  | -- | Record fields: @C {f1 :: T1, f2 :: T2}@.
    RecCon Con [Field]

-- | A data type declared in the module being compiled, as @descOf@
-- gives it: the type's name and its constructors, in order.
data DataDesc = DataDesc Con [Constr]

-- | Stands for a use of a suspended macro in a type, once the plugin
-- has replaced the use. The module fails before GHC typechecks it or
-- runs a splice around it: see Note [Stand-ins] in
-- "Macrame.Internal.Expand".
data SuspendedMacroUse

-- | The same, for a use in an expression.
suspendedMacroUse :: a
suspendedMacroUse =
  errorWithoutStackTrace "Macrame: a stand-in for a use of a suspended macro was run"
