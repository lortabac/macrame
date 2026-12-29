-- | The types of name bindings: placeholders and what gives them a
-- value. Types only, so terms can hold them.
--
-- See Note [Name bindings] in "Macrame.Internal.Names".
module Macrame.Internal.NameBinding
  ( -- * Name bindings
    NameBindings (..),
    nameBindings,
    noNameBindings,
    NameBinding (..),
    BindingValue (..),
    ComputedName (..),
    PlaceholderKind (..),
    PlaceholderUse (..),

    -- * Name expressions
    NameExpr (..),
    NameForm (..),
  )
where

import GHC.Data.FastString (FastString)
import GHC.Hs (GhcPs, LHsExpr)
import GHC.Parser.Annotation (LocatedN)
import GHC.Types.Name.Reader (RdrName)
import GHC.Types.SrcLoc (SrcSpan)
import GHC.Utils.Outputable (SDoc)
import Macrame.Internal.Diagnostic (NameCase)

-- | The name bindings of a clause, each after the ones it uses.
newtype NameBindings = NameBindings [NameBinding]

-- | The bindings, each after the ones it uses.
nameBindings :: NameBindings -> [NameBinding]
nameBindings (NameBindings bs) = bs

-- | A clause with no @where@ part.
noNameBindings :: NameBindings
noNameBindings = NameBindings []

-- | One name binding.
data NameBinding = NameBinding
  { placeholder :: LocatedN RdrName,
    value :: BindingValue,
    -- | The whole binding, for quoted lines.
    at :: SrcSpan,
    -- | The whole binding, printed, for when there is no source.
    written :: SDoc
  }

-- | What a binding gives its placeholder.
data BindingValue
  = -- | A name or a string.
    Computed ComputedName
  | -- | One fresh name per element of a list: a head variable or a
    -- loop variable.
    FreshList (LocatedN RdrName)

-- | A name expression, and what its text becomes.
data ComputedName = ComputedName
  { kind :: PlaceholderKind,
    expression :: NameExpr,
    -- | Only a placeholder the body uses has its value checked as a name.
    use :: PlaceholderUse
  }

-- | What a placeholder stands for in the body.
data PlaceholderKind = NamePlaceholder NameCase | StringPlaceholder

-- | Whether the body uses a placeholder.
data PlaceholderUse = UsedInBody | OnlyInBindings

-- | A name expression.
data NameExpr = NameExpr {at :: SrcSpan, form :: NameForm, written :: LHsExpr GhcPs}

-- | The forms of a name expression.
data NameForm
  = Text FastString
  | -- | A head variable.
    FromVariable (LocatedN RdrName)
  | FromPlaceholder (LocatedN RdrName)
  | Append NameExpr NameExpr
  | Capitalize NameExpr
  | Uncapitalize NameExpr
  | -- | The prefix, then the name.
    DropPrefix NameExpr NameExpr
