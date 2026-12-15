-- | Local declarations read for @descOf@, and the tags of its result.
-- Pure.
--
-- See Note [Describing a type] in "Macrame.Internal.Describe".
module Macrame.Internal.Description
  ( -- * Descriptions
    Description (..),
    Constructors (..),

    -- * The result's tags
    dataDescTerm,
    posConTag,
    recConTag,
    constrEntity,
    isPosCon,
    isRecCon,
  )
where

import Data.List.NonEmpty (NonEmpty)
import GHC.Parser.Annotation (noAnnSrcSpan)
import GHC.Types.Name.Occurrence (mkDataOcc, mkTcOcc)
import GHC.Types.Name.Reader (mkRdrUnqual)
import GHC.Types.SrcLoc (GenLocated (..), RealSrcSpan, SrcSpan)
import Macrame.Internal.Diagnostic (Diagnostic)
import Macrame.Internal.Scope (Entity (..))
import Macrame.Internal.Stub (sortsModule)
import Macrame.Internal.Term (Node (..), TagRef (..), Term (..))

-- | A local declaration, read for descOf.
data Description
  = Described Constructors
  | -- | A field type that does not read: the errors, at the field.
    Undescribable (NonEmpty Diagnostic)

-- | The constructors of a declaration, as a @[Constr]@ term located in
-- the declaration, and the spans of the uses written in its field
-- types.
data Constructors = Constructors {term :: Term, fieldUses :: [RealSrcSpan]}

-- | @DataDesc name constructors@, as a term at a span.
dataDescTerm :: SrcSpan -> Term -> Term -> Term
dataDescTerm at name cs =
  Term {at, metadata = [], node = Node (sortsTag at "DataDesc" "DataDesc") [name, cs]}

-- | The tag @PosCon@ of "Macrame.Internal.Sorts", at a span.
posConTag :: SrcSpan -> TagRef
posConTag at = sortsTag at "PosCon" "Constr"

-- | The tag @RecCon@ of "Macrame.Internal.Sorts", at a span.
recConTag :: SrcSpan -> TagRef
recConTag at = sortsTag at "RecCon" "Constr"

-- | The shape @Constr@ of "Macrame.Internal.Sorts".
constrEntity :: Entity
constrEntity = Entity sortsModule (mkTcOcc "Constr")

-- | Whether a tag is @PosCon@ of "Macrame.Internal.Sorts".
isPosCon :: TagRef -> Bool
isPosCon t = t.constructor == Entity sortsModule (mkDataOcc "PosCon")

-- | Whether a tag is @RecCon@ of "Macrame.Internal.Sorts".
isRecCon :: TagRef -> Bool
isRecCon t = t.constructor == Entity sortsModule (mkDataOcc "RecCon")

-- | A tag of "Macrame.Internal.Sorts": its constructor and its type.
sortsTag :: SrcSpan -> String -> String -> TagRef
sortsTag at c t =
  TagRef
    { written = L (noAnnSrcSpan at) (mkRdrUnqual (mkDataOcc c)),
      constructor = Entity sortsModule (mkDataOcc c),
      shape = Entity sortsModule (mkTcOcc t)
    }
