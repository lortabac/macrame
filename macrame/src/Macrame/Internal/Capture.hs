{-# LANGUAGE MonoLocalBinds #-}

-- | Names of this module's clauses that a local variable captures at a
-- use in the module.
--
-- See Note [Captured names].
module Macrame.Internal.Capture
  ( -- * Records
    Recorded (..),

    -- * Checking
    Captures (..),
    captured,

    -- * Internal

    -- | Exported for the unit tests.
    capturesOf,
  )
where

import Data.Data (Data, gmapQ)
import Data.Either (partitionEithers)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Typeable (cast)
import GHC.Hs (GhcRn, HsExpr, HsGroup)
import GHC.Types.Name (Name, nameOccName, nameSrcSpan)
import GHC.Types.Name.Occurrence (isVarOcc, occNameFS)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.SrcLoc (RealSrcSpan, SrcSpan (..))
import GHC.Utils.Outputable (ppr)
import GHC.Utils.Panic (pprPanic)
import Macrame.Internal.Clause (snippet)
import Macrame.Internal.Compat (localVar)
import Macrame.Internal.Diagnostic
  ( ClauseLine (..),
    Diagnostic (..),
    Expansion (..),
    Frame,
    MacroNameCaptured (..),
  )
import Macrame.Internal.References (OwnLanding (..))
import Macrame.Internal.Table (StoredResolution, WrittenSpace (..), writtenName)
import Macrame.Internal.Term (ClauseRef, Written (..))

{- Note [Captured names]

At a use in this module, a name of this module's clauses is left as
written, and GHC resolves it as at the top level. Inside the scope of a
local variable of the same name, GHC takes the local instead, while a
use in another module would get the top-level name. That is
MacroNameCaptured. Only values count: a local can't bind a constructor,
a type or a field.

  macro sumOf xs = sum xs
  f sum = expand sumOf [1, 2]   -- error: the local sum captures sum

At expansion, each such name that lands as a value is recorded, with the
location its code gets: that of the root where its clause was
instantiated. In the renamer hook, a local variable occurrence at that
location with the same spelling is a capture, if the name was in scope
at the top level where it was written. A name in scope nowhere is not
an error.

Where it is reported: a name in code is recorded when its clause is
instantiated, under that use's chain. A name alone is recorded where it
lands, so through an argument root it is reported at the outer use.

Not seen: a use inside a top-level splice expression is in no group.
GHC keeps no renamed copy of a top-level splice. A later fix could check
it in a spliceRunAction hook.

Known extra errors: records are told apart by spelling and location
only. Two clause names with one spelling in one root, or a built or
foreign name spelled like a clause name, give an extra error when one
of them is captured. Names in code that is later dropped are still
recorded, so they can add such an extra error too. In the groups it
sees, a capture is never missed.
-}

-- | A clause name recorded at expansion, with the chain of uses then,
-- innermost first.
data Recorded = Recorded {landing :: OwnLanding, chain :: [Frame]}

-- | The captures found, and the records left for later groups.
data Captures = Captures {errors :: [Diagnostic], kept :: [Recorded]}

-- | Check the records against a renamed group. The map holds what the
-- clauses' names resolved to at the top level, in their segment. See
-- Note [Captured names].
captured ::
  Map ClauseRef (Map (String, WrittenSpace) StoredResolution) ->
  [Recorded] ->
  HsGroup GhcRn ->
  Captures
captured refs rs g = capturesOf (localsIn g) inScope rs
  where
    inScope r =
      Map.member
        (writtenName r.landing.name, WrittenValue)
        (Map.findWithDefault Map.empty r.landing.written.clause refs)

-- | The occurrences of local variables in a group, by where they are.
localsIn :: HsGroup GhcRn -> Map RealSrcSpan [Name]
localsIn g = Map.fromListWith (++) [(r, [n]) | (r, n) <- go g]
  where
    go :: (Data a) => a -> [(RealSrcSpan, Name)]
    go x = case cast x of
      Just (e :: HsExpr GhcRn)
        | Just (RealSrcSpan r _, n) <- localVar e -> [(r, n)]
      _ -> concat (gmapQ go x)

-- | Check records against the local variables, by location. The
-- function says whether a record's name is in scope at the top level
-- where it was written.
capturesOf :: Map RealSrcSpan [Name] -> (Recorded -> Bool) -> [Recorded] -> Captures
capturesOf locals inScope rs = Captures {errors, kept}
  where
    (errors, kept) = partitionEithers (map one rs)
    one r = case filter (sameName r.landing) (localsAt r.landing.landedIn) of
      n : _ | inScope r -> Left (report r n)
      _ -> Right r
    localsAt at = Map.findWithDefault [] at locals
    sameName o n =
      isVarOcc (nameOccName n)
        && occNameFS (nameOccName n) == occNameFS (rdrNameOcc o.name)

-- | The error for a captured name: at its use, with the chain when it
-- was recorded, quoting the name where it was written.
report :: Recorded -> Name -> Diagnostic
report r n = case reverse r.chain of
  u : inner ->
    MacroNameCaptured
      MkMacroNameCaptured
        { expansion =
            Expansion
              { line = Just ClauseLine {text = quote, at = o.written.at},
                inner = reverse inner,
                use = u
              },
          name = o.name,
          binder = nameSrcSpan n
        }
  -- A name is recorded inside a use.
  [] -> pprPanic "Macrame.Internal.Capture.report" (ppr o.name)
  where
    o = r.landing
    quote = snippet o.written.clauseText o.written.at (ppr o.name)
