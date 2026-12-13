-- | Resolving names at parse time, and checking the answers against
-- GHC's after renaming.
--
-- See Note [The scope] in "Macrame.Internal.Scope" and
-- Note [Checking with GHC].
module Macrame.Internal.Resolve
  ( -- * Imports
    importSpec,
    loadImports,

    -- * Segments
    Segment (..),
    Split (..),
    segments,
    segmentOf,
    groupSegment,

    -- * Resolving
    Resolved (..),
    Fallback (..),
    resolveAt,
    uniqueNames,
    resolveAll,

    -- * Checking with GHC
    lookupGhc,
    compareWith,
    Answers (..),
    Judged (..),
    judgeNames,
    classify,
  )
where

import Data.Data (Data, gmapQ)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Typeable (cast)
import GHC.Data.FastString (FastString)
import GHC.Data.Maybe (MaybeErr (..))
import GHC.Driver.DynFlags (xopt)
import GHC.Driver.Env (HscEnv (..))
import GHC.Hs
  ( GhcPs,
    GhcRn,
    HsDecl (..),
    HsGroup,
    HsModule (..),
    IE (..),
    IEWildcard (..),
    ImportDecl (..),
    ImportDeclQualifiedStyle (..),
    ImportListInterpretation (..),
    LHsDecl,
  )
import GHC.Iface.Load (WhereFrom (..), loadInterface)
import GHC.LanguageExtensions qualified as LangExt
import GHC.Parser.Annotation (LocatedN, getLocA, locA)
import GHC.Rename.Names (renameRawPkgQual)
import GHC.Tc.Utils.Monad (initIfaceLoad)
import GHC.Types.Avail (AvailInfo (..))
import GHC.Types.Name (Name, nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence (isDataOcc, isTcOcc)
import GHC.Types.Name.Reader
  ( FieldsOrSelectors (..),
    GlobalRdrEnv,
    LookupGRE (..),
    RdrName (..),
    WhichGREs (..),
    greName,
    lookupGRE,
    rdrNameOcc,
  )
import GHC.Types.SrcLoc
  ( GenLocated (..),
    RealSrcLoc,
    RealSrcSpan,
    SrcSpan (..),
    realSrcSpanEnd,
    realSrcSpanStart,
    srcSpanFile,
    unLoc,
  )
import GHC.Unit.Finder (findImportedModule)
import GHC.Unit.Finder qualified as Finder
import GHC.Unit.Module (IsBootInterface (..), ModuleName, moduleName)
import GHC.Unit.Module.ModIface (mi_exports)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Utils.Outputable (text)
import Macrame.Internal.Clause (Group (..), Signature (..))
import Macrame.Internal.Compat (itemHead)
import Macrame.Internal.Diagnostic
  ( Alternatives (..),
    Answer (..),
    Diagnostic (..),
    Disagreement (..),
    GhcAnswer (..),
    ResolutionMismatch (..),
    ResolutionProblem (..),
  )
import Macrame.Internal.Scope
  ( Avail (..),
    Bundle (..),
    Children (..),
    Entity (..),
    Exports (..),
    ImportList (..),
    ImportSpec (..),
    Item (..),
    ListMode (..),
    Resolution (..),
    Scope,
    Space (..),
    entities,
    fromEntities,
    resolve,
    spaceOf,
    toGlobal,
    withImplicitPrelude,
  )
import Macrame.Internal.Walk (Context (..), Event (..), Owner (..), What (..))
import Macrame.Internal.Walk qualified as Walk

{- Note [Checking with GHC]

At parse time the plugin resolves names in its own scope and keeps the
answers (see Note [State between hooks] in "Macrame.Internal.Pending").
After GHC renames a declaration group, the plugin asks GHC's
environment the same questions, for the names of that group's segment,
and compares. GHC's environment then holds the imports and the
definitions of this group and the earlier ones: exactly what the
plugin's scope for the segment holds, if the plugin got it right.

The first group whose position in the module's file falls in segment
k compares the names of segment k. All the positions of a group fall
in one segment: code a splice generates carries the splice's start,
which counts as after the splice. A group with no position in the file
is an empty one (a module that starts with a splice, or a last splice
that generates nothing): it takes the next segment not yet compared.
So the names inside a first splice are compared in the empty group
before it, whose environment has the imports only.

A name written inside a top-level splice belongs to the segment before
it: GHC renames the splice with the earlier groups only.

A difference is one of three things:

- the plugin found nothing and GHC one entity: code the plugin can't
  see defines it (a splice or an expansion);
- GHC finds the name ambiguous, and its candidates include all the
  plugin found: some candidates come from such code;
- anything else: a bug of the plugin's resolver.

Limits:

- the names of a segment that never got a group are compared after
  typechecking, against the final environment. They are lost when
  typechecking fails;
- a splice with no real position (one another plugin added) still cuts
  a segment, but is not counted, so later segment numbers are off;
- positions compare by file first, so with LINE pragmas (code from
  alex or happy) a name can get the wrong segment.
-}

-- Imports

-- | One import as plain data.
importSpec :: ImportDecl GhcPs -> Maybe Exports -> ImportSpec
importSpec d ex =
  ImportSpec
    { qualifier = unLoc (fromMaybe d.ideclName d.ideclAs),
      unqualified = case d.ideclQualified of
        NotQualified -> True
        _ -> False,
      items = list <$> d.ideclImportList,
      exports = ex,
      source = case d.ideclSource of
        IsBoot -> True
        NotBoot -> False
    }
  where
    list (how, L _ ies) =
      ImportList
        { mode = case how of
            Exactly -> Only
            EverythingBut -> Hiding,
          entries = mapMaybe (item . unLoc) ies
        }

-- | An item of an import list. Module re-exports and docs give none.
item :: IE GhcPs -> Maybe Item
item ie = case ie of
  IEVar _ w _ -> named w NoChildren
  IEThingAbs _ w _ -> named w NoChildren
  IEThingAll _ w _ -> named w AllChildren
  IEThingWith _ w wildcard subs _ -> named w $ case wildcard of
    IEWildcard _ -> AllChildren
    NoIEWildcard ->
      SomeChildren [rdrNameOcc (unLoc n) | Just n <- map (itemHead . unLoc) subs]
  _ -> Nothing
  where
    named w c = do
      n <- itemHead (unLoc w)
      pure Item {name = rdrNameOcc (unLoc n), children = c}

-- | The imports of a module, with what each brings in, read from the
-- interfaces. GHC reads the same interfaces right after, from its
-- cache.
loadImports :: HscEnv -> ModSummary -> HsModule GhcPs -> IO [ImportSpec]
loadImports env ms m = traverse (one . unLoc) imports
  where
    imports =
      withImplicitPrelude
        (xopt LangExt.ImplicitPrelude ms.ms_hspp_opts)
        (moduleName ms.ms_mod)
        m.hsmodImports
    one d = do
      let name = unLoc d.ideclName
          pkg = renameRawPkgQual env.hsc_unit_env name d.ideclPkgQual
      found <- findImportedModule env name pkg
      ex <- case found of
        Finder.Found _ mod' -> do
          r <-
            initIfaceLoad env $
              loadInterface (text "macrame") mod' (ImportByUser d.ideclSource)
          pure $ case r of
            Succeeded iface -> Just (Exports (mapMaybe avail (mi_exports iface)))
            Failed _ -> Nothing
        _ -> pure Nothing
      pure (importSpec d ex)

avail :: AvailInfo -> Maybe Avail
avail a = case a of
  Avail n -> Single <$> entity n
  AvailTC n ns -> fmap WithChildren (Bundle <$> entity n <*> traverse entity ns)

entity :: Name -> Maybe Entity
entity n = (\m -> Entity {home = m, occ = nameOccName n}) <$> nameModule_maybe n

-- Segments

-- | A part of the module between two top-level splices, counted from 1.
newtype Segment = Segment Int
  deriving (Eq, Ord, Show)

-- | The declarations, cut at each top-level splice.
data Split = Split
  { -- | The segments, in order.
    parts :: NonEmpty [LHsDecl GhcPs],
    -- | The splices' spans.
    splices :: [RealSrcSpan]
  }

-- | Cut the declarations at each top-level splice.
segments :: [LHsDecl GhcPs] -> Split
segments = foldr step (Split ([] :| []) [])
  where
    realSpan d = [s | RealSrcSpan s _ <- [getLocA d]]
    step d (Split (seg :| segs) spans) = case unLoc d of
      SpliceD _ _ -> Split ([] :| seg : segs) (realSpan d ++ spans)
      _ -> Split ((d : seg) :| segs) spans

-- | The segment of a name: one more than the number of splices that
-- start at or before it, without the splice it is inside, if any. A
-- name at the start of a naked splice (@makeThings ''T@) is inside it.
segmentOf :: [RealSrcSpan] -> SrcSpan -> Segment
segmentOf splices s = case s of
  RealSrcSpan r _ -> Segment (1 + length [p | p <- splices, before p r, not (inside r p)])
  UnhelpfulSpan _ -> Segment 1
  where
    before p r = realSrcSpanStart p <= realSrcSpanStart r
    inside r p = before p r && realSrcSpanEnd r <= realSrcSpanEnd p

-- | The segment of a position of a group. Code a splice generates
-- starts where the splice starts, and belongs to the segment after it.
segmentAt :: [RealSrcSpan] -> RealSrcLoc -> Segment
segmentAt splices l = Segment (1 + length (filter after splices))
  where
    after s = realSrcSpanStart s == l || realSrcSpanEnd s <= l

-- | The segment of a declaration group: the one of its first position
-- in the module's file. Nothing for an empty group. See
-- Note [Checking with GHC].
groupSegment :: FastString -> [RealSrcSpan] -> HsGroup GhcRn -> Maybe Segment
groupSegment file splices g =
  segmentAt splices . realSrcSpanStart
    <$> listToMaybe [s | s <- realSpans g, srcSpanFile s == file]

-- | Every real span inside.
realSpans :: (Data a) => a -> [RealSrcSpan]
realSpans x = case cast x of
  Just (RealSrcSpan s _) -> [s]
  Just (UnhelpfulSpan _) -> []
  Nothing -> concat (gmapQ realSpans x)

-- Resolving

-- | What the plugin decided for one written name.
data Resolved = MkResolved
  { name :: RdrName,
    -- | Where it is reported.
    at :: SrcSpan,
    -- | The segment whose scope answered. A name in a macro clause has
    -- the segment of the macro's signature.
    segment :: Segment,
    found :: Resolution,
    -- | The same spelling in the data namespace, for a type name the
    -- plugin did not find. See Note [Fallback spellings].
    fallback :: Maybe Fallback
  }

-- | A type name looked up again as a data constructor.
data Fallback = Fallback {name :: RdrName, found :: Resolution}

-- | Resolve a name in the scope of a segment. No fallback.
resolveAt :: NonEmpty Scope -> Segment -> LocatedN RdrName -> Resolved
resolveAt scopes seg@(Segment k) (L l r) =
  MkResolved
    { name = r,
      at = locA l,
      segment = seg,
      found = resolve here r,
      fallback = Nothing
    }
  where
    here = case drop (k - 1) (NonEmpty.toList scopes) of
      s : _ -> s
      [] -> NonEmpty.last scopes

-- | One name per position and spelling, the first one kept: the one
-- with a fallback, when it comes first.
uniqueNames :: [Resolved] -> [Resolved]
uniqueNames = go Map.empty
  where
    -- The spans seen for each name. SrcSpan has no Ord, but one name
    -- is written at few places.
    go seen rs = case rs of
      [] -> []
      r : rest
        | r.at `elem` Map.findWithDefault [] r.name seen -> go seen rest
        | otherwise -> r : go (Map.insertWith (++) r.name [r.at] seen) rest

-- | For tests: every qualified or uppercase name the module refers to,
-- names in macro clauses included. Definitions, binders, import and
-- export lists are left out.
resolveAll :: NonEmpty Scope -> [RealSrcSpan] -> [Group] -> [Event] -> [Resolved]
resolveAll scopes splices groups events =
  [ resolveAt scopes (segmentFor e.context.owner n) n
  | e@Event {what = NameEvent role n} <- events,
    occurrence role,
    swept (unLoc n)
  ]
  where
    occurrence role = case role of
      Walk.ExprOccurrence -> True
      Walk.TypeOccurrence -> True
      Walk.OtherOccurrence -> True
      _ -> False
    swept r = case r of
      Qual _ _ -> True
      Unqual o -> isDataOcc o || isTcOcc o
      _ -> False
    segmentFor owner n = case owner of
      InClausesOf m
        | Just s <- signatureOf m -> segmentOf splices s.at
      _ -> segmentOf splices (getLocA n)
    signatureOf m =
      listToMaybe [s | Group {name = g, signature = Just s} <- groups, g == m]

-- Checking with GHC

-- | What GHC's environment says about a name, asked as the renamer
-- asks it. Values include record fields.
lookupGhc :: GlobalRdrEnv -> RdrName -> Resolution
lookupGhc env r =
  fromEntities (mapMaybe (entity . greName) (lookupGRE env (LookupRdrName r which)))
  where
    which = case spaceOf (rdrNameOcc r) of
      Just Values ->
        RelevantGREs
          { includeFieldSelectors = WantBoth,
            lookupVariablesForFields = True,
            lookupTyConsAsWell = False
          }
      _ -> SameNameSpace

{- Note [Fallback spellings]

A type name in a signature that the plugin can't find may still be a
data constructor, promoted to a type (DataKinds). So the plugin also
looks up the same spelling in the data namespace, and keeps the answer
as the name's fallback. Only a spelling that could be a constructor
gets one: an uppercase name, or an operator that starts with a colon.

After renaming, the type spelling is compared first, as for any name.
The fallback is compared only when GHC misses the type spelling too.
So a written name gets at most one message.
-}

-- | Compare the plugin's answer with GHC's. See
-- Note [Checking with GHC] and Note [Fallback spellings].
compareWith :: ModuleName -> GlobalRdrEnv -> Resolved -> Maybe Diagnostic
compareWith m env r = mismatch <$> judgeNames typeAnswers dataAnswers
  where
    typeAnswers =
      Answers {plugin = entities r.found, ghc = entities (lookupGhc env r.name)}
    dataAnswers =
      (\f -> Answers {plugin = entities f.found, ghc = entities (lookupGhc env f.name)})
        <$> r.fallback
    mismatch j = case j of
      AboutType p -> problem r.name p
      AboutFallback p -> problem (maybe r.name (.name) r.fallback) p
    problem n p =
      ResolutionMismatch
        MkResolutionMismatch {at = r.at, name = n, inModule = m, problem = p}

-- | What the plugin and GHC found for one spelling.
data Answers = Answers {plugin :: [Entity], ghc :: [Entity]}

-- | A difference, and which spelling it is about.
data Judged
  = AboutType ResolutionProblem
  | -- | About the fallback spelling, the data constructor.
    AboutFallback ResolutionProblem

-- | Judge a name from the answers for its spelling, and for its
-- fallback spelling if it has one. See Note [Fallback spellings].
judgeNames :: Answers -> Maybe Answers -> Maybe Judged
judgeNames t fallback = case (t.ghc, fallback) of
  ([], Just d) -> AboutFallback <$> classify d.plugin d.ghc
  _ -> AboutType <$> classify t.plugin t.ghc

-- | How the plugin's entities and GHC's differ, if they do. See
-- Note [Checking with GHC].
classify :: [Entity] -> [Entity] -> Maybe ResolutionProblem
classify ours theirs = case ours of
  [] -> case theirs of
    [] -> Nothing
    [_] -> Just UnseenDefinition
    g : h : more -> Just (UnseenCandidates (alternatives g h more))
  p : ps
    | Set.fromList ours == Set.fromList theirs -> Nothing
    | g : h : more <- theirs,
      all (`elem` theirs) ours ->
        Just (UnseenCandidates (alternatives g h more))
    | otherwise ->
        Just (Disagreement MkDisagreement {plugin = answer p ps, ghc = ghcAnswer})
  where
    answer e es = case es of
      [] -> One (toGlobal e)
      f : more -> Several (alternatives e f more)
    ghcAnswer = case theirs of
      [] -> GhcNotInScope
      g : more -> GhcFound (answer g more)
    alternatives a b more = Alternatives (toGlobal a) (fmap toGlobal (b :| more))
