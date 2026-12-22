-- | The stub @name = Macro@ that stands for a macro after its clauses
-- are gone.
--
-- See Note [Stubs].
module Macrame.Internal.Stub
  ( -- * Stubs
    stub,
    macroConstructor,
    standInType,
    standInValue,
    sortsModule,
    descOfEntity,
  )
where

import Data.Proxy (Proxy (..))
import Data.Typeable (tyConModule, tyConPackage, typeRep, typeRepTyCon)
import GHC.Hs (GhcPs, HsDecl (..), HsExpr (..), LHsDecl, noExtField)
import GHC.Parser.Annotation (LocatedN, noAnnSrcSpan)
import GHC.Types.Name.Occurrence (mkDataOcc, mkTcOcc, mkVarOcc)
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan)
import GHC.Unit.Module (Module, mkModule, mkModuleName, moduleUnit, stringToUnit)
import Macrame.Internal.Compat (mkStubBind)
import Macrame.Internal.Scope (Entity (..))
import Macrame.Internal.Sorts qualified as Sorts

{- Note [Stubs]

The plugin removes the clauses of a macro and adds, right after its
signature, the binding

  name = Macro

So the name still exists for GHC: the signature has a binding, exports
and imports work, and GHC warns "Defined but not used" for a macro
nobody uses or exports. The binder sits at the name in the signature,
everything else at the whole signature, so GHC's messages about the
stub point there. The origin is FromSource, as for code the user wrote,
so GHC gives its usual warnings.

The constructor is an original name (Orig) of Macrame.Internal.Sorts,
the module that defines it and exports it. An original name skips the
scope and every export list, so the user's module need not import
anything for it, and Macrame can export the type without the
constructor.

The stand-ins for uses of suspended macros are original names of the
same module, for the same reasons: see Note [Stand-ins] in
"Macrame.Internal.Expand".

The unit and module come from Typeable, so they are the ones of the
macrame library the plugin was built with.

descOf = Macro, in module Macrame, is a stub written by hand in the
library. It has no clauses and no table: the plugin knows it by its
entity, and reads a declaration in place of a clause.
-}

-- | The data constructor 'Sorts.Macro', as an original name. See
-- Note [Stubs].
macroConstructor :: RdrName
macroConstructor = Orig sortsModule (mkDataOcc "Macro")

-- | The type 'Sorts.SuspendedMacroUse', as an original name. See
-- Note [Stand-ins] in "Macrame.Internal.Expand".
standInType :: RdrName
standInType = Orig sortsModule (mkTcOcc "SuspendedMacroUse")

-- | The value 'Sorts.suspendedMacroUse', as an original name.
standInValue :: RdrName
standInValue = Orig sortsModule (mkVarOcc "suspendedMacroUse")

-- | The module that defines the sorts, "Macrame.Internal.Sorts", in
-- the macrame library the plugin was built with.
sortsModule :: Module
sortsModule =
  mkModule (stringToUnit (tyConPackage tc)) (mkModuleName (tyConModule tc))
  where
    tc = typeRepTyCon (typeRep (Proxy @Sorts.Macro))

-- | The stub of a macro: the name as written in its signature, and the
-- span of the whole signature. See Note [Stubs].
stub :: LocatedN RdrName -> SrcSpan -> LHsDecl GhcPs
stub name sig =
  L (noAnnSrcSpan sig) (ValD noExtField (mkStubBind name body))
  where
    body = L (noAnnSrcSpan sig) (HsVar noExtField (L (noAnnSrcSpan sig) macroConstructor))

-- | The macro @descOf@ of module "Macrame", in the macrame library the
-- plugin was built with. See Note [Stubs].
descOfEntity :: Entity
descOfEntity =
  Entity
    { home = mkModule (moduleUnit sortsModule) (mkModuleName "Macrame"),
      occ = mkVarOcc "descOf"
    }
