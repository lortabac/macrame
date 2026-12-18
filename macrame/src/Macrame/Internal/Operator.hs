-- | Warnings for an operator (:\@) in scope: macros read it as
-- metadata.
--
-- See Note [The operator (:@)].
module Macrame.Internal.Operator
  ( -- * Warnings
    operatorImports,
    operatorDefinitions,
  )
where

import Data.List (nub)
import GHC.Data.Bag (bagToList)
import GHC.Hs (GhcRn, HsGroup)
import GHC.Hs.Utils (hsGroupBinders)
import GHC.Types.Name (nameOccName, nameSrcSpan)
import GHC.Types.Name.Occurrence (mkDataOcc, mkTcOcc, occNameString)
import GHC.Types.Name.Reader
  ( GlobalRdrEltX (..),
    GlobalRdrEnv,
    ImpDeclSpec (..),
    ImportSpec (..),
    LookupGRE (..),
    WhichGREs (..),
    lookupGRE,
  )
import GHC.Unit.Module (ModuleName, moduleName)
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    MetadataOperatorInScope (..),
    OperatorSource (..),
  )

{- Note [The operator (:@)]

Macros read :@ as metadata, so a module that defines one, or imports
one without a qualifier, gets a warning. Both name spaces count:
data a :@ b = a :@ b gives two warnings.

A definition is reported where GHC places the binder (the start of an
infix declaration), at each group, so splices count too. An import is
reported at its declaration, at the first group.

These are warnings of the renamer hook: they are lost when the module
fails.
-}

-- | The operator's name.
operator :: String
operator = ":@"

-- | Warnings for the imports that bring (:\@) into scope without a
-- qualifier, one per import declaration.
operatorImports :: GlobalRdrEnv -> [Diagnostic]
operatorImports env =
  [ MetadataOperatorInScope
      MkMetadataOperatorInScope
        { at = d.is_dloc,
          source = ImportedFrom (moduleName d.is_mod)
        }
  | d <- nub (map (.is_decl) specs),
    not d.is_qual
  ]
  where
    specs =
      [ s
      | o <- [mkDataOcc operator, mkTcOcc operator],
        g <- lookupGRE env (LookupOccName o SameNameSpace),
        s <- bagToList g.gre_imp
      ]

-- | Warnings for the operators (:\@) a group defines.
operatorDefinitions :: ModuleName -> HsGroup GhcRn -> [Diagnostic]
operatorDefinitions here group =
  [ MetadataOperatorInScope
      MkMetadataOperatorInScope {at = nameSrcSpan n, source = DefinedIn here}
  | n <- nub (hsGroupBinders group),
    occNameString (nameOccName n) == operator
  ]
