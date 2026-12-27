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
    Waiting (..),
    captured,
    capturedInSplice,
    localsInSplice,

    -- * Internal

    -- | Exported for the unit tests.
    capturesOf,
  )
where

import Control.Applicative ((<|>))
import Data.Data (Data, gmapQ)
import Data.Either (partitionEithers)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Typeable (cast)
import GHC.Hs (GhcRn, GhcTc, HsExpr (..), HsGroup, LHsExpr)
import GHC.Parser.Annotation (locA)
import GHC.Types.Name (Name, getName, isInternalName, nameOccName, nameSrcSpan)
import GHC.Types.Name.Occurrence (isVarOcc, occNameFS)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), RealSrcSpan, SrcSpan (..))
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
location with the same spelling is a capture, if the name is in scope
at the top level where it was written: in the clause's segment, as the
lookups of the bodies find it (see Note [Looking names up] in
"Macrame.Internal.Rename"). A name in scope nowhere is not an error.

A splice an expansion generates cuts a segment into groups, and GHC
renames the code before it first. So a matched record whose name isn't
found yet waits. It is reported at the first later group whose lookups
find the name, and dropped if none does. A name once found stays found,
so that is safe. Each record is reported once.

Where it is reported: a name in code is recorded when its clause is
instantiated, under that use's chain. A name alone is recorded where it
lands, so through an argument root it is reported at the outer use.

Top-level splices: their code is in no group, since GHC keeps no
renamed copy of a top-level splice. So the splice hook matches the
records that land in one just before GHC runs it, against the
typechecked expression and the renamed bodies of its quotations (see
Note [Splices] in "Macrame.Internal.Plugin"). A splice nested in a
declaration is renamed with its group, which keeps its code: its
records are matched there.

Known extra errors: records are told apart by spelling and location
only. Two clause names with one spelling in one root, or a built or
foreign name spelled like a clause name, give an extra error when one
of them is captured. Names in code that is later dropped are still
recorded, so they can add such an extra error too.

Late errors: a capture that waits is reported only when GHC reaches the
definition. A failed splice or a renaming error on the way stops the
module, and the capture is not reported. A type error doesn't stop it,
so both errors show.
-}

-- | A clause name recorded at expansion, with the chain of uses then,
-- innermost first.
data Recorded = Recorded {landing :: OwnLanding, chain :: [Frame]}

-- | A record GHC resolved to a local variable, with that local, whose
-- name the lookups had not found at the top level yet.
data Waiting = Waiting {record :: Recorded, binder :: Name}

-- | The captures found, the records left for later groups, and the
-- records still waiting for their name.
data Captures = Captures
  {errors :: [Diagnostic], kept :: [Recorded], unsettled :: [Waiting]}

-- | Check the waiting records, then the records, against a renamed
-- group. The map holds what the clauses' names resolved to at the top
-- level, in their segment. See Note [Captured names].
captured ::
  Map ClauseRef (Map (String, WrittenSpace) StoredResolution) ->
  [Waiting] ->
  [Recorded] ->
  HsGroup GhcRn ->
  Captures
captured refs ws rs g = capturesOf (localsIn g) (inTopScope refs) ws rs

-- | The same check, against a top-level splice about to run.
capturedInSplice ::
  Map ClauseRef (Map (String, WrittenSpace) StoredResolution) ->
  [Waiting] ->
  [Recorded] ->
  LHsExpr GhcTc ->
  Captures
capturedInSplice refs ws rs e =
  capturesOf (localsInSplice e) (inTopScope refs) ws rs

-- | Whether a record's name is in scope at the top level where it was
-- written.
inTopScope ::
  Map ClauseRef (Map (String, WrittenSpace) StoredResolution) -> Recorded -> Bool
inTopScope refs r =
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

-- | The occurrences of local variables in a typechecked splice, by
-- where they are, those in its quotations included.
localsInSplice :: LHsExpr GhcTc -> Map RealSrcSpan [Name]
localsInSplice e = Map.fromListWith (++) [(r, [n]) | (r, n) <- go Nothing e]
  where
    -- The location of the nearest expression around.
    go :: (Data a) => Maybe RealSrcSpan -> a -> [(RealSrcSpan, Name)]
    go around x = case cast x of
      Just (L l ex :: LHsExpr GhcTc)
        | RealSrcSpan r _ <- locA l -> expr (Just r) ex
      _ -> case cast x of
        Just (ex :: HsExpr GhcTc) -> expr around ex
        _ -> case cast x of
          -- A quotation keeps its body renamed.
          Just (ex :: HsExpr GhcRn)
            | Just (RealSrcSpan r _, n) <- localVar ex -> [(r, n)]
          _ -> concat (gmapQ (go around) x)
    expr :: Maybe RealSrcSpan -> HsExpr GhcTc -> [(RealSrcSpan, Name)]
    expr around ex = case ex of
      -- Up to 9.12 the typechecker drops the location of a variable's
      -- own name: take the one of the nearest expression around it.
      -- Generated code carries its root's location everywhere, so the
      -- record still matches.
      HsVar _ (L l v)
        | isInternalName (getName v),
          Just r <- real (locA l) <|> around ->
            [(r, getName v)]
      _ -> concat (gmapQ (go around) ex)
    real s = case s of
      RealSrcSpan r _ -> Just r
      UnhelpfulSpan _ -> Nothing

-- | Check records against the local variables, by location. A record
-- that matches a local waits, with the old waiting ones, until its name
-- is in scope. The function says whether a record's name is in scope at
-- the top level where it was written.
capturesOf ::
  Map RealSrcSpan [Name] -> (Recorded -> Bool) -> [Waiting] -> [Recorded] -> Captures
capturesOf locals inScope ws rs = Captures {errors, kept, unsettled}
  where
    (matched, kept) = partitionEithers (map match rs)
    match r = case filter (sameName r.landing) (localsAt r.landing.landedIn) of
      n : _ -> Left Waiting {record = r, binder = n}
      [] -> Right r
    (errors, unsettled) = partitionEithers (map settle (ws ++ matched))
    settle w
      | inScope w.record = Left (report w.record w.binder)
      | otherwise = Right w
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
