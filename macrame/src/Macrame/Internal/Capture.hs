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
    Local (..),
    Locals,
    capturesOf,
  )
where

import Data.Data (Data, gmapQ)
import Data.Either (partitionEithers)
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Typeable (cast)
import GHC.Data.Strict qualified as Strict
import GHC.Hs (GhcRn, GhcTc, HsExpr (..), HsGroup, LHsExpr)
import GHC.Parser.Annotation (locA)
import GHC.Types.Name (Name, getName, isInternalName, nameOccName, nameSrcSpan)
import GHC.Types.Name.Occurrence (isVarOcc, occNameFS)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.SrcLoc
  ( BufSpan,
    GenLocated (..),
    RealSrcSpan,
    SrcSpan (..),
    getBufSpan,
    noSrcSpan,
  )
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
instantiated. In the renamer hook, a local variable occurrence that is
that name (see below) is a capture, if the name is in scope at the top
level where it was written: in the clause's segment, as the lookups of
the bodies find it (see Note [Looking names up] in
"Macrame.Internal.Rename"). A name in scope nowhere is not an error.

Which occurrence is a recorded name: all the code of a root has the
root's location, so file, line and column are not enough. But a SrcSpan
also holds the offsets in the source (its BufSpan), which GHC keeps and
never shows. So in the code of a root:

- a name of this module's clauses keeps the offsets where it was
  written;
- a name of another module's clauses, or a built one, has those of the
  use. Its own are offsets in another file, and could be equal to some
  here by accident;
- an expression that is only such a name has the same offsets. Other
  code has none, or those of the use. The placeholder of a head variable
  has none.

An occurrence is a recorded name if location, spelling and offsets are
the same. If it has no offsets, location and spelling decide: GHC took
its location from something that is not the name, and a missed capture
would be silent. The cases we know:

- a pun of a head variable, C {v}: GHC gives the variable the location
  of the field, not the one of the name v is bound to. This can be a
  capture;
- up to 9.12, in a top-level splice, a head variable that is the last
  statement of a do: only the location of the statement is left. This
  can be a capture too;
- a variable GHC adds, like those of a record wildcard, C {..}, or, in
  a top-level splice, the fromInteger of a literal with
  RebindableSyntax;
- a variable a nested splice makes.

The last two are never a capture, so they give an extra error if a
clause name with that spelling lands in the same root.

The offsets also tell apart two names of this module written at the same
file, line and column: in a file included twice, or after two equal LINE
pragmas.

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

One error per place written: a clause instantiated twice in one root
gives its names the same offsets each time. Each is recorded once, with
the chain of the first time, and reported once if any is captured. So
the chain can show the other use of the clause.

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

-- | An occurrence of a local variable, with the offsets in the source
-- that its location holds, if any.
data Local = Local {offsets :: Strict.Maybe BufSpan, name :: Name}

-- | Occurrences of local variables, by where they are.
type Locals = Map RealSrcSpan [Local]

-- | The occurrences given, by where they are. Those with no place in a
-- file are left out.
localsAt :: [(SrcSpan, Name)] -> Locals
localsAt ls =
  Map.fromListWith
    (++)
    [(r, [Local {offsets = b, name = n}]) | (RealSrcSpan r b, n) <- ls]

-- | The occurrences of local variables in a group.
localsIn :: HsGroup GhcRn -> Locals
localsIn = localsAt . go
  where
    go :: (Data a) => a -> [(SrcSpan, Name)]
    go x = case cast x of
      Just (e :: HsExpr GhcRn) | Just l <- localVar e -> [l]
      _ -> concat (gmapQ go x)

-- | The occurrences of local variables in a typechecked splice, those
-- in its quotations included.
localsInSplice :: LHsExpr GhcTc -> Locals
localsInSplice = localsAt . go noSrcSpan
  where
    -- The location is the one of the nearest expression around.
    go :: (Data a) => SrcSpan -> a -> [(SrcSpan, Name)]
    go around x = case cast x of
      Just (L l ex :: LHsExpr GhcTc) -> expr (locA l `orElse` around) ex
      _ -> case cast x of
        Just (ex :: HsExpr GhcTc) -> expr around ex
        _ -> case cast x of
          -- A quotation keeps its body renamed.
          Just (ex :: HsExpr GhcRn) | Just l <- localVar ex -> [l]
          _ -> concat (gmapQ (go around) x)
    expr :: SrcSpan -> HsExpr GhcTc -> [(SrcSpan, Name)]
    expr around ex = case ex of
      -- Up to 9.12 the typechecker drops the location of a variable's
      -- own name: take the one of the nearest expression around it.
      HsVar _ (L l v)
        | isInternalName (getName v) -> [(locA l `orElse` around, getName v)]
      _ -> concat (gmapQ (go around) ex)
    orElse l around = case l of
      RealSrcSpan _ _ -> l
      UnhelpfulSpan _ -> around

-- | Check records against the local variables. A record that matches a
-- local waits, with the old waiting ones, until its name is in scope.
-- The function says whether a record's name is in scope at the top
-- level where it was written.
capturesOf :: Locals -> (Recorded -> Bool) -> [Waiting] -> [Recorded] -> Captures
capturesOf ls inScope ws rs = Captures {errors, kept, unsettled}
  where
    (matched, kept) = partitionEithers (map match rs)
    match r = case capturing r.landing (Map.findWithDefault [] r.landing.landedIn ls) of
      l : _ -> Left Waiting {record = r, binder = l.name}
      [] -> Right r
    (errors, unsettled) = partitionEithers (map settle (ws ++ matched))
    settle w
      | inScope w.record = Left (report w.record w.binder)
      | otherwise = Right w

-- | Of the local variables where a name landed, those that are that
-- name: the ones with its spelling and offsets, then those with its
-- spelling where the offsets of one side are missing.
capturing :: OwnLanding -> [Local] -> [Local]
capturing o ls = same ++ filter unknown others
  where
    (same, others) = partition (\l -> l.offsets == own) (filter spelled ls)
    own = getBufSpan o.written.at
    unknown l = own == Strict.Nothing || l.offsets == Strict.Nothing
    spelled l =
      isVarOcc (nameOccName l.name)
        && occNameFS (nameOccName l.name) == occNameFS (rdrNameOcc o.name)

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
