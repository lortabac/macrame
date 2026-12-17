{-# LANGUAGE DataKinds #-}

-- | The top-level scope of a module, built at parse time, and lookups
-- in it. Pure: imports come in as plain data, so tests can build them
-- by hand.
--
-- See Note [The scope].
module Macrame.Internal.Scope
  ( -- * Entities
    Space (..),
    spaceOf,
    Entity (..),
    toGlobal,

    -- * Imports
    ImportSpec (..),
    ImportList (..),
    ListMode (..),
    Item (..),
    Children (..),
    Exports (..),
    Avail (..),
    Bundle (..),
    withImplicitPrelude,

    -- * Scopes
    Scope,
    scope,
    withDefinitions,
    staged,
    importScope,
    definitions,
    definedNames,

    -- * Local constructors
    ConstructorOrigin (..),
    constructorOrigins,

    -- * Lookups
    Resolution (..),
    resolve,
    asValue,
    fromEntities,
    entities,
  )
where

import Data.Data (Data, gmapQ)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sortBy)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Typeable (Typeable, cast)
import GHC.Data.FastString (LexicalFastString (..))
import GHC.Hs
  ( ClsInstDecl (..),
    CollectFlag (..),
    FieldOcc,
    GhcPs,
    HsBindLR (..),
    HsDataDefn (..),
    HsDecl (..),
    InstDecl (..),
    LHsDecl,
    LImportDecl,
    Pass (..),
    PatSynBind (..),
    RecordPatSynField,
    TyClDecl (..),
    collectPatBinders,
  )
import GHC.Hs.Utils
  ( LConsWithFields (..),
    TyDeclBinders (..),
    hsDataFamInstBinders,
    hsForeignDeclsBinders,
    hsLTyClDeclBinders,
  )
import GHC.Parser.Annotation (LocatedN, noLocA)
import GHC.Parser.Header (mkPrelImports)
import GHC.Types.Name (nameModule_maybe, nameOccName)
import GHC.Types.Name.Occurrence
  ( OccName,
    isDataOcc,
    isFieldOcc,
    isTcOcc,
    isVarOcc,
    mkDataOccFS,
    mkRecFieldOccFS,
    mkTcOccFS,
    mkVarOccFS,
    occNameFS,
    occNameString,
  )
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), noSrcSpan, unLoc)
import GHC.Unit.Module (Module, ModuleName, moduleName, stableModuleCmp)
import GHC.Utils.Lexeme (isLexCon)
import Language.Haskell.Syntax.Decls (isTypeDataDefnCons)
import Macrame.Internal.Diagnostic (Global (..))

{- Note [The scope]

The plugin resolves some names itself, at parse time, before GHC has
renamed the module. It uses the top level of the module: what the
module's source defines, and what its imports bring in, read from the
export lists of the imported modules. Local variables play no part.

What it can't see:

- a definition that an expansion or a Template Haskell splice adds;
- anything a declaration splice defines.

So GHC is the authority: after renaming, each name the plugin resolved
is looked up in GHC's environment too, and a difference is an error
(see "Macrame.Internal.Resolve").

Splices: a top-level splice cuts the module into segments, as it cuts
it into declaration groups for GHC. A name sees every import, and the
definitions of its own segment and of the earlier ones. A name in a
macro clause belongs to the segment of the macro's signature, where the
stub stands. A naked line that is a use looks like a splice, but is
expanded before GHC sees it, so it does not cut. 'staged' gives one
scope per segment.

Namespaces: values include record fields (a field is a value for a
lookup, as for GHC with every field kind wanted). The constructors of
a type data declaration live in the type namespace, as in GHC.

Limit: an import list item or a hiding item @name@ takes every field
of that spelling. GHC skips a field with no selector there
(NoFieldSelectors), but export lists don't say which fields have one.
So, if M has a selector-less field name:

- @import M (name)@, where M also has a function name, gives two
  entities here and one in GHC: a disagreement message;
- @import M hiding (name)@ hides the field here but not in GHC: an
  unseen definition message.

The interface of the module that defines the field does say it, but
the plugin doesn't read it.

Limit: for @F(x)@, where F is both a parent (a data family) and a child
(an associated type of class K), the plugin looks for x among the
children of F and of K. GHC looks only among those of F.

A record field's name carries a parent: the first constructor of its
declaration (of its data instance, for a data family), or the pattern
synonym for a field of a record pattern synonym. GHC names fields the
same way.
-}

-- | The namespaces the plugin resolves in.
data Space
  = -- | Variables and record fields.
    Values
  | -- | Data constructors and pattern synonyms.
    Constructors
  | -- | Type constructors and classes.
    Types
  deriving (Eq, Ord, Show)

-- | The space of an occurrence. Nothing for a type variable.
spaceOf :: OccName -> Maybe Space
spaceOf o
  | isVarOcc o || isFieldOcc o = Just Values
  | isDataOcc o = Just Constructors
  | isTcOcc o = Just Types
  | otherwise = Nothing

-- | A top-level thing: its module and its name. The 'OccName' keeps
-- GHC's namespace, with the parent of a field.
data Entity = Entity {home :: Module, occ :: OccName}
  deriving (Eq, Ord)

-- | An entity as diagnostics show it.
toGlobal :: Entity -> Global
toGlobal e = Global {home = moduleName e.home, name = e.occ}

-- Imports

-- | One import, as plain data.
data ImportSpec = ImportSpec
  { -- | The @as@ name, else the module name.
    qualifier :: ModuleName,
    -- | False for a @qualified@ import.
    unqualified :: Bool,
    items :: Maybe ImportList,
    -- | Nothing if the interface could not be loaded. Then the import
    -- brings nothing: GHC reports the import itself.
    exports :: Maybe Exports,
    -- | A @{-# SOURCE #-}@ import.
    source :: Bool
  }

-- | An import list.
data ImportList = ImportList {mode :: ListMode, entries :: [Item]}

-- | @import M (...)@ or @import M hiding (...)@.
data ListMode = Only | Hiding

-- | An item of an import list. The name is the one the parser made: it
-- has the namespace a keyword implies (@pattern P@: data, @type (+)@:
-- type).
data Item = Item {name :: OccName, children :: Children}

-- | The part in parentheses after an item.
data Children = NoChildren | AllChildren | SomeChildren [OccName]

-- | What a module exports.
newtype Exports = Exports [Avail]

-- | A mirror of GHC's @AvailInfo@.
data Avail = Single Entity | WithChildren Bundle

-- | A parent and its exported children. The parent is among the
-- members if and only if the module exports it.
data Bundle = Bundle {parent :: Entity, members :: [Entity]}

-- | The module's imports, with the implicit @import Prelude@ in front
-- when GHC would add it. The flag is whether ImplicitPrelude is on.
withImplicitPrelude :: Bool -> ModuleName -> [LImportDecl GhcPs] -> [LImportDecl GhcPs]
withImplicitPrelude implicit m is = mkPrelImports m noSrcSpan implicit is ++ is

-- | Every entity of an avail.
availEntities :: Avail -> [Entity]
availEntities a = case a of
  Single e -> [e]
  WithChildren b -> b.members

-- | The entities an import brings in.
imported :: ImportSpec -> [Entity]
imported i = case i.exports of
  Nothing -> []
  Just (Exports avails) -> case i.items of
    Nothing -> everything
    Just (ImportList Only items) -> concatMap (selected avails) items
    Just (ImportList Hiding items) ->
      let hidden = Set.fromList (concatMap (hiddenBy avails) items)
       in filter (`Set.notMember` hidden) everything
    where
      everything = concatMap availEntities avails

-- | What an item of an import list selects.
selected :: [Avail] -> Item -> [Entity]
selected avails it = case spaceOf it.name of
  Just Types -> case it.children of
    NoChildren -> spelled [Types]
    AllChildren -> own ++ concat [b.members | b <- bundles, b.parent `elem` own]
    SomeChildren ns ->
      own ++ [c | b <- bundles, holdsItem b, c <- b.members, sameSpelling c ns]
  Just s -> spelled [s]
  Nothing -> []
  where
    spelled ss =
      [ e
      | e <- concatMap availEntities avails,
        spaceOf e.occ `elem` map Just ss,
        occNameFS e.occ == occNameFS it.name
      ]
    -- The item itself is always imported, even when it is only a
    -- child, like an associated type. T(..) adds the children of T;
    -- T(x) adds x from the bundle T is in, as GHC does.
    bundles = [b | WithChildren b <- avails]
    holdsItem b = b.parent `elem` own || any (`elem` own) b.members
    -- The item's own entities. A bundle counts by its parent's entity,
    -- not its spelling: a module can export a lone field whose parent,
    -- from another module, has the item's spelling.
    own = spelled [Types]
    sameSpelling e ns = occNameFS e.occ `elem` map occNameFS ns

-- | What an item of a hiding list hides. An item in the type
-- namespace with no parentheses hides the constructor of that spelling
-- too, even when written @type X@: GHC drops the keyword there.
hiddenBy :: [Avail] -> Item -> [Entity]
hiddenBy avails it = case (it.children, spaceOf it.name) of
  (NoChildren, Just Types) ->
    [ e
    | e <- concatMap availEntities avails,
      spaceOf e.occ `elem` [Just Types, Just Constructors],
      occNameFS e.occ == occNameFS it.name
    ]
  _ -> selected avails it

-- Scopes

-- | Where an entity can be found. 'LexicalFastString' since
-- 'GHC.Data.FastString.FastString' has no 'Ord'.
data Slot = Slot
  { -- | Nothing when unqualified.
    qualifier :: Maybe ModuleName,
    space :: Space,
    spelling :: LexicalFastString
  }
  deriving (Eq, Ord)

-- | The top-level scope of a module. See Note [The scope].
newtype Scope = Scope (Map Slot (Set Entity))

instance Semigroup Scope where
  Scope a <> Scope b = Scope (Map.unionWith Set.union a b)

instance Monoid Scope where
  mempty = Scope Map.empty

-- | An entity under some qualifiers.
under :: [Maybe ModuleName] -> Entity -> Scope
under qs e = case spaceOf e.occ of
  Nothing -> mempty
  Just s ->
    Scope . Map.fromList $
      [(slot q s e.occ, Set.singleton e) | q <- qs]

slot :: Maybe ModuleName -> Space -> OccName -> Slot
slot q s o = Slot {qualifier = q, space = s, spelling = LexicalFastString (occNameFS o)}

-- | The definitions of some declarations: unqualified, and under the
-- module's own name.
local :: Module -> [LHsDecl GhcPs] -> Scope
local m ds = foldMap (under [Nothing, Just (moduleName m)]) (definitions m ds)

-- | What some imports bring in.
importScope :: [ImportSpec] -> Scope
importScope = foldMap one
  where
    one i =
      foldMap
        (under ([Nothing | i.unqualified] ++ [Just i.qualifier]))
        (imported i)

-- | The scope of a module without splices.
scope :: Module -> [LHsDecl GhcPs] -> [ImportSpec] -> Scope
scope m ds is = local m ds <> importScope is

-- | Add the definitions of some declarations.
withDefinitions :: Module -> [LHsDecl GhcPs] -> Scope -> Scope
withDefinitions m ds s = local m ds <> s

-- | One scope per segment: the scope of segment k has every import and
-- the definitions of segments 1 to k. See Note [The scope].
staged :: Module -> NonEmpty [LHsDecl GhcPs] -> [ImportSpec] -> NonEmpty Scope
staged m segs is = fmap (<> importScope is) (NonEmpty.scanl1 (<>) (fmap (local m) segs))

-- | The top-level names that some declarations define. A declaration
-- splice defines nothing the plugin can see.
definitions :: Module -> [LHsDecl GhcPs] -> [Entity]
definitions m = map (Entity m) . concatMap (defined . unLoc)

-- | The names some declarations define at top level, in their name
-- spaces.
definedNames :: [LHsDecl GhcPs] -> [OccName]
definedNames = concatMap (defined . unLoc)

defined :: HsDecl GhcPs -> [OccName]
defined d = case d of
  ValD _ b -> case b of
    FunBind {fun_id = n} -> [occ n]
    PatBind {pat_lhs = p} -> map rdrNameOcc (collectPatBinders CollNoDictBinders p)
    PatSynBind _ PSB {psb_id = n, psb_args = args} ->
      occ n : [field (occ n) f | f <- patSynFields args]
    _ -> []
  TyClD _ t ->
    let bs = hsLTyClDeclBinders (noLocA t)
     in occ (fst bs.tyDeclMainBinder)
          : map (occ . fst) bs.tyDeclATs
          ++ map occ bs.tyDeclOpSigs
          ++ consAndFields (isTypeData t) bs.tyDeclConsWithFields
  InstD _ i -> case i of
    DataFamInstD _ f -> consAndFields False (hsDataFamInstBinders f)
    ClsInstD _ c ->
      concatMap (consAndFields False . hsDataFamInstBinders . unLoc) c.cid_datafam_insts
    _ -> []
  ForD _ f -> map occ (hsForeignDeclsBinders [noLocA f])
  _ -> []
  where
    occ :: GenLocated l RdrName -> OccName
    occ = rdrNameOcc . unLoc

-- | What declares a data constructor of the module.
data ConstructorOrigin
  = -- | A data or newtype declaration, of this type.
    FromData OccName
  | -- | A pattern synonym, not a data constructor.
    FromPatternSynonym
  | -- | A data family instance.
    FromFamilyInstance

-- | The data constructors and pattern synonyms that some declarations
-- define, and what declares each. Found as 'definitions' finds them.
-- The constructors of a type data declaration are types, so they are
-- left out.
constructorOrigins :: [LHsDecl GhcPs] -> Map OccName ConstructorOrigin
constructorOrigins = Map.fromList . concatMap (origins . unLoc)
  where
    origins d = case d of
      ValD _ (PatSynBind _ PSB {psb_id = n}) -> [(occ n, FromPatternSynonym)]
      TyClD _ t ->
        let bs = hsLTyClDeclBinders (noLocA t)
            parent = FromData (occ (fst bs.tyDeclMainBinder))
         in [(c, parent) | not (isTypeData t), c <- constructors bs.tyDeclConsWithFields]
      InstD _ i -> case i of
        DataFamInstD _ f -> instances (hsDataFamInstBinders f)
        ClsInstD _ c ->
          concatMap (instances . hsDataFamInstBinders . unLoc) c.cid_datafam_insts
        _ -> []
      _ -> []
    instances cf = [(c, FromFamilyInstance) | c <- constructors cf]
    constructors cf = [rdrNameOcc (unLoc c) | (c, _) <- cf.consWithFieldIndices]
    occ :: GenLocated l RdrName -> OccName
    occ = rdrNameOcc . unLoc

-- | Whether a declaration is a type data declaration.
isTypeData :: TyClDecl GhcPs -> Bool
isTypeData t = case t of
  DataDecl {tcdDataDefn = HsDataDefn {dd_cons = cs}} -> isTypeDataDefnCons cs
  _ -> False

-- | Constructors and fields. Every field's parent is the first
-- constructor. Constructors of a type data declaration are types.
consAndFields :: Bool -> LConsWithFields 'Parsed -> [OccName]
consAndFields typeData cf = case cf.consWithFieldIndices of
  [] -> []
  cs@((L _ first, _) : _) ->
    [con (rdrNameOcc (unLoc c)) | (c, _) <- cs]
      ++ [field (rdrNameOcc first) f | f <- IntMap.elems cf.consFields]
  where
    con o = if typeData then mkTcOccFS (occNameFS o) else o

-- | The name of a field with this parent. The field's name is the
-- first name inside it.
field :: (Data a) => OccName -> a -> OccName
field p f = case located f of
  L _ r : _ -> mkRecFieldOccFS (occNameFS p) (occNameFS (rdrNameOcc r))
  [] -> p

-- | The fields of a record pattern synonym.
patSynFields :: (Data a) => a -> [FieldOcc GhcPs]
patSynFields = concatMap (find @(FieldOcc GhcPs)) . find @(RecordPatSynField GhcPs)

-- | Every value of type b inside, outermost first.
find :: forall b a. (Data a, Typeable b) => a -> [b]
find x = case cast x of
  Just b -> [b]
  Nothing -> concat (gmapQ (find @b) x)

located :: (Data a) => a -> [LocatedN RdrName]
located = find

-- Lookups

-- | What a name refers to.
data Resolution
  = NotInScope
  | Found Entity
  | -- | Sorted by module, then by name.
    Ambiguous Entity (NonEmpty Entity)

-- | Look a name up. An original name resolves to itself, an exact one
-- to its module if it has one. Type variables never resolve.
resolve :: Scope -> RdrName -> Resolution
resolve (Scope s) r = case r of
  Unqual o -> look Nothing o
  Qual m o -> look (Just m) o
  Orig m o -> Found (Entity m o)
  Exact n -> case nameModule_maybe n of
    Just m -> Found (Entity m (nameOccName n))
    Nothing -> NotInScope
  where
    look q o = case spaceOf o of
      Nothing -> NotInScope
      Just sp ->
        fromEntities . Set.toList $
          Map.findWithDefault Set.empty (slot q sp o) s

-- | The same name in a value namespace: an uppercase one as a data
-- constructor, any other as a variable. A name after @expand@ in a type
-- is parsed as a type name.
asValue :: RdrName -> RdrName
asValue r = case r of
  Unqual o -> Unqual (respell (occNameFS o))
  Qual m o -> Qual m (respell (occNameFS o))
  _ -> r
  where
    respell fs
      | isLexCon fs = mkDataOccFS fs
      | otherwise = mkVarOccFS fs

-- | A resolution from some entities. Duplicates count once.
fromEntities :: [Entity] -> Resolution
fromEntities es = case sortEntities (Set.toList (Set.fromList es)) of
  [] -> NotInScope
  [e] -> Found e
  e : more : rest -> Ambiguous e (more :| rest)

-- | The entities of a resolution, none, one or more.
entities :: Resolution -> [Entity]
entities r = case r of
  NotInScope -> []
  Found e -> [e]
  Ambiguous e es -> e : NonEmpty.toList es

-- | Sort by module, then by name, in a stable way. The 'Ord' of
-- 'Entity' compares uniques, which change between runs.
sortEntities :: [Entity] -> [Entity]
sortEntities = sortBy order
  where
    order a b = stableModuleCmp a.home b.home <> comparing (occNameString . (.occ)) a b
