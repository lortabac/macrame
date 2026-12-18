-- | Looking the names of bodies up after GHC renamed the defining
-- module, and marking what macros use.
--
-- See Note [Looking names up] and Note [Names macros use].
module Macrame.Internal.Rename
  ( -- * Answers
    lookUpName,
    lookUpGroup,

    -- * Marks
    markUsed,
    importedGREs,
  )
where

import Data.Char (isUpper)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import GHC.Data.FastString (fsLit, unpackFS)
import GHC.Rename.Env (addUsedGREs)
import GHC.Rename.Utils (DeprecationWarnings (..))
import GHC.Tc.Types (TcGblEnv (..), TcM)
import GHC.Tc.Utils.Monad (updTcRef)
import GHC.Types.Name (nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence
  ( NameSpace,
    dataName,
    fieldOcc_maybe,
    isDataOcc,
    isTcOcc,
    mkOccNameFS,
    occNameFS,
    occNameString,
    tcClsName,
  )
import GHC.Types.Name.Reader
  ( FieldsOrSelectors (..),
    GlobalRdrElt,
    GlobalRdrEltX (..),
    GlobalRdrEnv,
    LookupGRE (..),
    Parent (..),
    RdrName (..),
    WhichGREs (..),
    greName,
    greParent,
    lookupGRE,
    rdrNameOcc,
  )
import GHC.Types.Name.Set (extendNameSetList)
import GHC.Unit.Module
  ( mkModuleName,
    moduleName,
    moduleNameString,
    moduleUnit,
    unitString,
  )
import Macrame.Internal.Compat (childrenNamed)
import Macrame.Internal.Pending (ImportUsed (..), Lookup (..), Pending (..))
import Macrame.Internal.Resolve (Segment)
import Macrame.Internal.Scope (Entity (..))
import Macrame.Internal.Table
  ( EntitySpace (..),
    StoredEntity (..),
    StoredReference (..),
    StoredResolution (..),
    WrittenSpace (..),
    withReferences,
    writtenName,
  )
import Macrame.Internal.Term (ClauseRef (..))

{- Note [Looking names up]

The names of the bodies (see Note [Names resolved where they are
written] in "Macrame.Internal.References") are looked up in the
renamer hook, in GHC's environment, so they refer to what GHC finds.

Each body sees the scope of its macro's signature, the segment it is
in. The renamer hook runs once per declaration group. At a group of
segment k, the names of segment k are looked up, and also those of
every later segment that had no group yet, for a first result.
Later groups look them up again, and the last lookup wins. Once a
segment had a group of its own, groups of earlier segments never
touch it.

For example, with segments 1, 2 and 3 (two splices): the group of
segment 1 looks up all three; the group of segment 3 looks up 3 again.
If segment 2 never gets a group, it keeps the result of segment 1's
group, which has the same scope as far as GHC can tell.

Segments at or after a line left as written are not looked up: GHC
fails on the line anyway.

A binder of an instance (a method, its signature, an associated type)
is looked up among the members of the instance's class, as GHC does.
When the class is not found where the body is written (it is
generated at the use, or comes from a head variable), the binder is
left as written: the use resolves it against the class it sees.

Everything a lookup finds is marked: a name of this module is kept
alive (it may be unexported, and only bodies use it), an imported one
counts as used, so its import is not reported unused. All the
candidates of an ambiguous name are marked.
-}

-- | What GHC's environment finds for a written name, in a name space.
lookUpName :: GlobalRdrEnv -> RdrName -> WrittenSpace -> [GlobalRdrElt]
lookUpName env r space = case space of
  WrittenValue -> look r (RelevantGREsFOS WantNormal)
  -- A label of a record with another constructor is left out, when
  -- the constructor is known.
  WrittenField con ->
    let fields = look r (RelevantGREsFOS WantField)
        parents =
          [greParent c | Just w <- [con], c <- look (readBack dataName w) SameNameSpace]
     in case [f | f <- fields, greParent f `elem` parents] of
          [] -> fields
          some -> some
  WrittenConstructor -> look (inSpace dataName r) SameNameSpace
  WrittenType -> look (inSpace tcClsName r) SameNameSpace
  -- A member of the instance's class, as GHC looks it up: only the
  -- class's own members, in scope. When the class is not found here,
  -- nothing: the member is left as written.
  WrittenMember cls -> case classes cls of
    [c] ->
      [ m
      | m <- lookupGRE env (childrenNamed c (rdrNameOcc r)),
        greParent m == ParentIs (greName c)
      ]
    _ -> []
  where
    look n w = lookupGRE env (LookupRdrName n w)
    classes cls = [c | Just w <- [cls], c <- look (readBack tcClsName w) SameNameSpace]

-- | A name as written, read back, in a name space.
readBack :: NameSpace -> String -> RdrName
readBack ns s = case break (== '.') (reverse s) of
  (o@(_ : _), '.' : m@(_ : _))
    | isUpper (last m) -> Qual (mkModuleName (reverse m)) (occ (reverse o))
  _ -> Unqual (occ s)
  where
    occ = mkOccNameFS ns . fsLit

-- | The name in another name space.
inSpace :: NameSpace -> RdrName -> RdrName
inSpace ns r = case r of
  Unqual o -> Unqual (mkOccNameFS ns (occNameFS o))
  Qual m o -> Qual m (mkOccNameFS ns (occNameFS o))
  _ -> r

-- | Do the lookups for a group of a segment, and give what they
-- found, to mark. See Note [Looking names up].
lookUpGroup :: GlobalRdrEnv -> Segment -> Pending -> (Pending, [GlobalRdrElt])
lookUpGroup env k p =
  ( p
      { ownGroup,
        references,
        table = withReferences (stored references) p.table
      },
    concatMap snd now
  )
  where
    due l = l.segment == k || (l.segment > k && not (Set.member l.segment p.ownGroup))
    now = [(l, lookUpName env l.name l.writtenSpace) | l <- p.lookups, due l]
    ownGroup = Set.insert k p.ownGroup
    references = foldl' add p.references now
    add m (l, gres) =
      Map.alter (Just . setOne . fromMaybe Map.empty) l.clause m
      where
        key = (writtenName l.name, l.writtenSpace)
        setOne = case resolutionOf gres of
          Just v -> Map.insert key v
          Nothing -> Map.delete key

-- | The references of each clause, as the table stores them.
stored ::
  Map ClauseRef (Map (String, WrittenSpace) StoredResolution) ->
  Map (String, Int) [StoredReference]
stored = Map.fromList . map one . Map.toList
  where
    one (c, rs) =
      ( (c.macroName, c.index),
        [ StoredReference {written = w, writtenSpace = s, resolution = m}
        | ((w, s), m) <- Map.toList rs
        ]
      )

-- | What a lookup found, to store. Nothing if not in scope.
resolutionOf :: [GlobalRdrElt] -> Maybe StoredResolution
resolutionOf gres = case sortOn (\e -> (e.home, e.occ)) (mapMaybe entity gres) of
  [] -> Nothing
  [e] -> Just (Refers e)
  e : f : more -> Just (AmbiguousAmong e (f :| more))

-- | The entity of a GRE, with its name space.
entity :: GlobalRdrElt -> Maybe StoredEntity
entity g = do
  let n = greName g
      o = nameOccName n
  m <- nameModule_maybe n
  pure
    StoredEntity
      { unit = unitString (moduleUnit m),
        home = moduleNameString (moduleName m),
        occ = occNameString o,
        entitySpace = case fieldOcc_maybe o of
          Just parent -> FieldSpace (unpackFS parent)
          Nothing
            | isDataOcc o -> ConstructorSpace
            | isTcOcc o -> TypeSpace
            | otherwise -> ValueSpace
      }

-- | Mark what lookups found: names of this module are kept alive,
-- imported ones count as used. See Note [Looking names up].
markUsed :: TcGblEnv -> [GlobalRdrElt] -> TcM ()
markUsed env gres = do
  updTcRef env.tcg_keep (`extendNameSetList` [greName g | g <- gres, g.gre_lcl])
  addUsedGREs NoDeprecationWarnings [g | g <- gres, not g.gre_lcl]

{- Note [Names macros use]

After expansion nothing names the macros and tags a module used, so
GHC would report their imports unused, and local ones as not used.
So at the first group, whose environment has every import, every
macro name and tag the plugin resolved is marked: imported ones count
as used, local ones are kept alive (see Note [Kept names] in
"Macrame.Internal.Plugin").

An imported name is looked up as written, qualifier included, so each
import and each name is marked on its own. A tag marks only its
constructor: GHC counts that as a use of its type.
-}

-- | The GREs of an imported name used through macros.
importedGREs :: GlobalRdrEnv -> ImportUsed -> [GlobalRdrElt]
importedGREs env u =
  [ g
  | g <- lookupGRE env (LookupRdrName u.name SameNameSpace),
    not g.gre_lcl,
    let n = greName g,
    nameModule_maybe n == Just u.entity.home,
    nameOccName n == u.entity.occ
  ]
