-- | The macros of other modules: their tables, fetched by module
-- identity, and their clauses, parsed again from the stored text and
-- read in the module being compiled.
--
-- See Note [Macro tables] in "Macrame.Internal.Table" and
-- Note [Loading macros].
module Macrame.Internal.Load
  ( -- * Tables
    fetch,
    importedSort,
    listsMacro,
    unreadableMacro,

    -- * Macros
    Need (..),
    needsOf,
    LoadedMacros (..),
    load,

    -- * Dependencies
    dependencyFiles,

    -- * For tests
    forgetAll,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (filterM)
import Data.Foldable (toList)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Data.FastString (fsLit)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.DynFlags (DynFlags)
import GHC.Driver.Env (HscEnv, prepareAnnotations)
import GHC.Fingerprint (Fingerprint)
import GHC.Hs (GhcPs, LHsExpr, LMatch)
import GHC.Iface.Load (loadSysInterface)
import GHC.Parser (parseDeclaration)
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Parser.Lexer (ParseResult (..), getPsErrorMessages, initParserState, unP)
import GHC.Tc.Utils.Monad (initIfaceLoad)
import GHC.Types.Error (isEmptyMessages)
import GHC.Types.Name.Occurrence (OccName, dataName, mkOccName, occNameString, varName)
import GHC.Types.Name.Reader (RdrName, mkRdrUnqual)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, mkRealSrcLoc, unLoc)
import GHC.Unit.Home.ModInfo (HomeModInfo (..))
import GHC.Unit.Module (Module, mkModule, mkModuleName, moduleName, stringToUnit)
import GHC.Unit.Module.Location (ml_hi_file, ml_hs_file)
import GHC.Unit.Module.ModIface (ModIface)
import GHC.Unit.Module.ModSummary (ModSummary (..), ms_home_srcimps)
import GHC.Utils.Misc (modificationTimeIfExists)
import GHC.Utils.Outputable (ppr, text, vcat, (<+>))
import GHC.Utils.Panic (pprPanic)
import Macrame.Internal.Check (Env (..), MacroLookup (..), TypeLookup (..), checkBody)
import Macrame.Internal.Clause
  ( Body (..),
    Equation (..),
    clauseBlock,
    equationOf,
    snippet,
  )
import Macrame.Internal.Compat
  ( graphSourceHash,
    ifaceHash,
    isHomeModule,
    lookupHomeModule,
    moduleLocation,
    sourceHash,
  )
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    MalformedSignature (..),
    Shown (..),
    SignatureProblem (..),
    UnknownMacro (..),
    UnknownReason (NoTable, SortUnreadable, TypeNotInSource),
  )
import Macrame.Internal.Expand (Clause (..), Clauses (..), Table, bindingSpans)
import Macrame.Internal.Names
  ( ClauseNames (..),
    NameBindings,
    readClauseNames,
    scopeVariables,
  )
import Macrame.Internal.NoCode
  ( Generation,
    Kept (..),
    SourceHash (..),
    forgetTables,
    keptTable,
  )
import Macrame.Internal.Pattern
  ( Head (..),
    Lookups (..),
    Position (..),
    readHead,
  )
import Macrame.Internal.Pattern qualified as Pattern
import Macrame.Internal.Reader (Got (..), readBodyDecls, readBodyExpr, readBodyType)
import Macrame.Internal.References (BodyNames (..), referencesOf)
import Macrame.Internal.Report (message)
import Macrame.Internal.Scope (Entity (..), Resolution (..), asValue, toGlobal)
import Macrame.Internal.Signature
  ( Blocker,
    Imported (..),
    Verdict (..),
    importedMacroSort,
    readShape,
  )
import Macrame.Internal.Sort (MacroSort (..))
import Macrame.Internal.Stub (descOfEntity)
import Macrame.Internal.Table
  ( Extensions,
    NameSpaceTag (..),
    Stored (..),
    StoredClause (..),
    StoredMacro (..),
    StoredName (..),
    fromAnnotations,
    spaceTag,
    unpack,
    withExtensions,
    writtenName,
  )
import Macrame.Internal.Tags
  ( TagContext (..),
    TagTable (..),
    constructorLookupWith,
    fetched,
    learnType,
    learned,
    localDeclaredOf,
    tagAnchor,
    tagLookupWith,
  )
import Macrame.Internal.Term
  ( Sorted (..),
    SourcePlace,
    Term (..),
    WrittenAs (..),
    referents,
  )
import Macrame.Internal.Walk (clauseEvents)
import System.IO.Unsafe (unsafePerformIO)

{- Note [Loading macros]

To expand a use of a macro of another module, the plugin needs its
clauses, read as the module's own clauses are:

1. Fetch the table of the macro's module, by identity: from the home
   package table if the module was compiled in this session, else
   from its interface file. We read annotations with
   'prepareAnnotations', as GHC does. With no annotation, the table
   kept in memory for a module without code generation, if it was
   built from the same source: same hash as the interface's source
   hash, or the module graph's. See
   Note [Without code generation] in "Macrame.Internal.NoCode".
2. Parse each stored clause again, with the extensions the defining
   module had on. Positions name the defining module's file.
3. Read its head and body as the defining module did, but look up its
   tags and macro names in what the table stored for that clause: they
   resolved in the defining module. The clause keeps the other names
   stored for it, for expansion. The checks that need GHC (the type
   of a tag, the sort of a macro) run by identity.
4. Do the same for every macro its bodies expand or name, whatever its
   module: a body can use a helper the using module does not import.

A table is read once per interface: the cache is keyed by module and
checked against the interface's hash. A table from memory is also
checked against the kept table it came from: without code the
interface's hash may not change when the table does. A missing table
is not cached: a later compile of the module may give it one. Each
using module still records every module whose table it reached,
cached or not: those are its dependencies (see
Note [Table dependencies] in "Macrame.Internal.Plugin").

descOf has no table and no clauses: it is never loaded. The type
named after it in a stored clause is not looked up here: a name written
in another module can't be a type of this one, which expansion
decides.

A clause that does not read again is a bug: it read in its own module.
The one exception is a macro name whose module lost its table since
(possible in GHCi): that is reported at the use.
-}

-- * Tables

-- | Where a table comes from.
data Origin
  = -- | The interface's annotation.
    FromInterface
  | -- | The table kept in memory, with this generation.
    FromMemory Generation
  deriving (Eq)

-- | What a cached table was read from. See Note [Loading macros].
data Version = Version
  { -- | The hash of the interface.
    iface :: Fingerprint,
    -- | Where the table came from.
    origin :: Origin
  }
  deriving (Eq)

-- | What the cache keeps for one module.
data Cached = Cached
  { -- | What the table was read from.
    version :: Version,
    -- | The module's table.
    stored :: Stored,
    -- | The macros read so far, by name. They go with the entry when
    -- the interface's hash changes.
    macros :: Map OccName Loaded
  }

-- | A macro of another module, read.
data Loaded = Loaded
  { clauses :: Clauses,
    -- | Where names bind in its clauses: binders and definitions.
    binders :: Set SourcePlace
  }

-- | Tables and macros read in this process. A global IORef, as in
-- "Macrame.Internal.Pending". Writes are atomic, for -j.
cache :: IORef (Map Module Cached)
cache = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE cache #-}

-- | A module's table, fetched by identity: from the home package table
-- or the interface file. Nothing if it has none. The module goes to
-- the table's list of modules fetched, from the cache or not.
fetch :: HscEnv -> IORef TagTable -> Module -> IO (Maybe Stored)
fetch env ref m = fmap (.stored) <$> fetchVersioned env ref m

-- | 'fetch', with what the table was read from: the cache entry. See
-- Note [Loading macros].
fetchVersioned :: HscEnv -> IORef TagTable -> Module -> IO (Maybe Cached)
fetchVersioned env ref m = do
  fetched ref m
  iface <- interfaceOf env m
  let h = ifaceHash iface
      -- With no hash in the interface, a module of this session has
      -- one in the module graph.
      source = SourceHash <$> (sourceHash iface <|> graphSourceHash env m)
      inMemory = maybe (pure Nothing) (keptTable m) source
  found <- Map.lookup m <$> readIORef cache
  hit <- case found of
    Just c | c.version.iface == h -> case c.version.origin of
      FromInterface -> pure (Just c)
      FromMemory g -> do
        k <- inMemory
        pure $ case k of
          Just k' | k'.generation == g -> Just c
          _ -> Nothing
    _ -> pure Nothing
  case hit of
    Just c -> pure (Just c)
    Nothing -> do
      anns <- prepareAnnotations env Nothing
      k <- inMemory
      case fromAnnotations anns m of
        Just s -> cached (Version h FromInterface) s
        Nothing -> case k of
          Just k'
            | Just s <- unpack k'.table ->
                cached (Version h (FromMemory k'.generation)) s
          _ -> do
            atomicModifyIORef' cache (\c -> (Map.delete m c, ()))
            pure Nothing
  where
    cached v s = do
      let fresh = Cached {version = v, stored = s, macros = Map.empty}
      atomicModifyIORef' cache (\c -> (Map.insert m fresh c, ()))
      pure (Just fresh)

-- | A module's interface. One that can't be loaded is GHC's error, as
-- for an import.
interfaceOf :: HscEnv -> Module -> IO ModIface
interfaceOf env m = do
  home <- lookupHomeModule env m
  case home of
    Just i -> pure i.hm_iface
    Nothing ->
      initIfaceLoad env (loadSysInterface (text "macrame") m)

-- | The sort of a macro of another module, from its stub. What was
-- learned goes to the table.
importedSort :: TagContext -> IORef TagTable -> Entity -> IO (Verdict MacroSort)
importedSort cx ref e = do
  t <- readIORef ref
  i <- importedMacroSort cx.env (localDeclaredOf cx) t.known e
  learned ref i.known
  pure i.verdict

-- | A macro read before from the table of this version.
cachedMacro :: Version -> Entity -> IO (Maybe Loaded)
cachedMacro v e = do
  c <- readIORef cache
  pure $ case Map.lookup e.home c of
    Just m | m.version == v -> Map.lookup e.occ m.macros
    _ -> Nothing

-- | Keep a macro read from the table of this version. If the entry
-- changed since, the macro is dropped.
cacheMacro :: Version -> Entity -> Loaded -> IO ()
cacheMacro v e l = atomicModifyIORef' cache (\c -> (Map.adjust add e.home c, ()))
  where
    add c
      | c.version == v =
          Cached
            { version = c.version,
              stored = c.stored,
              macros = Map.insert e.occ l c.macros
            }
      | otherwise = c

-- | Forget every table read or kept, as a new process would.
forgetAll :: IO ()
forgetAll = do
  atomicModifyIORef' cache (const (Map.empty, ()))
  forgetTables

-- * Macros

-- | A macro to load.
data Need = Need
  { entity :: Entity,
    -- | The use of this module through which the macro is reached.
    -- Problems are reported there.
    at :: SrcSpan
  }

-- | The macros of other modules that this module's uses and bodies
-- expand or name, each with the use through which it is reached: the
-- outermost use itself, or, for a body, the first use that reaches its
-- macro through the bodies of this module. A body no use reaches
-- reports at itself.
--
-- For example: body A expands local macro B, and B's body expands C of
-- another module. A use of A needs C, reported at that use.
needsOf ::
  Module ->
  -- | The bodies of this module's macros, by macro.
  Map OccName [Term] ->
  -- | The outermost uses.
  [Term] ->
  [Need]
needsOf here bodies uses =
  [Need e at | (t, at) <- roots, e <- referents t, e.home /= here]
  where
    roots =
      [(u, u.at) | u <- uses]
        ++ [ (t, maybe t.at (.at) (reachedBy name))
           | (name, ts) <- Map.toList bodies,
             t <- ts
           ]
    -- The local macros a term expands or names.
    local t = [e.occ | e <- referents t, e.home == here]
    -- The local macros reached from some, through bodies.
    reached = go Set.empty
      where
        go seen todo = case todo of
          [] -> seen
          o : rest
            | Set.member o seen -> go seen rest
            | otherwise ->
                let next = concatMap local (Map.findWithDefault [] o bodies)
                 in go (Set.insert o seen) (next ++ rest)
    reachedBy o = listToMaybe [u | u <- uses, Set.member o (reached (local u))]

-- | What loading gives.
data LoadedMacros = LoadedMacros
  { -- | The macros read, to expand.
    table :: Table,
    -- | Where names bind in the clauses loaded.
    binders :: Set SourcePlace,
    diagnostics :: [Diagnostic]
  }

-- | Load the macros given, and every macro their bodies expand or
-- name. A macro that can't be expanded yet is left out: one with a
-- clause that is not read. See
-- Note [Loading macros].
load :: TagContext -> IORef TagTable -> ModSummary -> [Need] -> IO LoadedMacros
load cx ref ms = go Set.empty none
  where
    none = LoadedMacros {table = Map.empty, binders = mempty, diagnostics = []}
    go seen acc todo = case todo of
      [] -> pure acc {diagnostics = reverse acc.diagnostics}
      n : rest
        | n.entity.home == cx.here
            || n.entity == descOfEntity
            || Set.member n.entity seen ->
            go seen acc rest
        | otherwise -> do
            r <- visit cx ref ms n
            let seen' = Set.insert n.entity seen
            case r of
              Usable l -> go seen' (added n l acc) (needsIn n l ++ rest)
              Skipped -> go seen' acc rest
              Problems ds ->
                go seen' acc {diagnostics = reverse ds ++ acc.diagnostics} rest
    added n l acc =
      LoadedMacros
        { table = Map.insert n.entity l.clauses acc.table,
          binders = acc.binders <> l.binders,
          diagnostics = acc.diagnostics
        }
    needsIn n l = [Need e n.at | c <- toList l.clauses.clauses, e <- referents c.body]

-- | What became of one macro to load or read.
data ReadResult
  = Usable Loaded
  | -- | Not expanded yet: unknown to its table.
    Skipped
  | Problems [Diagnostic]

-- | Load one macro: from the cache, or read afresh.
visit :: TagContext -> IORef TagTable -> ModSummary -> Need -> IO ReadResult
visit cx ref ms n = do
  fetchedTable <- fetchVersioned cx.env ref e.home
  case fetchedTable of
    Nothing -> pure (Problems [noTable n.at (mkRdrUnqual e.occ) e.home])
    Just c -> do
      cached <- cachedMacro c.version e
      case cached of
        Just l -> pure (Usable l)
        Nothing -> readStored c.version c.stored
  where
    e = n.entity
    readStored ver s = case find (\sm -> sm.name == occNameString e.occ) s.macros of
      Nothing -> pure Skipped
      Just sm -> do
        v <- importedSort cx ref e
        r <- case v of
          Readable sort -> readMacro cx ref ms n s.extensions sm sort
          -- The defining module keeps the stub of every macro its
          -- tables can reach, so it is in its interface.
          _ ->
            pprPanic
              "Macrame.Internal.Load.visit"
              (text "the stub of a stored macro has no sort:" <+> ppr e.occ)
        case r of
          Usable l -> cacheMacro ver e l
          _ -> pure ()
        pure r

-- | A macro whose module has no table, reported at a use.
noTable :: SrcSpan -> RdrName -> Module -> Diagnostic
noTable at r m =
  UnknownMacro MkUnknownMacro {at, name = r, reason = NoTable (moduleName m)}

-- | A stored clause, parsed again.
data Parsed = Parsed
  { stored :: StoredClause,
    match :: LMatch GhcPs (LHsExpr GhcPs),
    equation :: Equation
  }

-- | One equation read: its head and its checked body, or what stopped
-- it.
data Step = Step Head NameBindings Sorted | Bad [Diagnostic] | Held (NonEmpty Blocker)

-- | Read a stored macro again: parse its clauses with the stored
-- extensions, read the heads and bodies with the stored names, and
-- check the bodies against the macro's sort. Problems are reported at
-- the use given. See Note [Loading macros].
readMacro ::
  TagContext ->
  IORef TagTable ->
  ModSummary ->
  Need ->
  Extensions ->
  StoredMacro ->
  MacroSort ->
  IO ReadResult
readMacro cx ref ms n extensions sm sort =
  case traverse (parseClause dflags) sm.clauses of
    -- It parsed in its own module, with these extensions.
    Left problem -> pure (bug (text problem))
    Right parsed -> do
      steps <- traverse (readClause cx ref e sort) parsed
      let bad = concat [ds | Bad ds <- toList steps]
          held = [() | Held _ <- toList steps]
      pure $ case traverse done (NonEmpty.zip steps parsed) of
        Just cs ->
          Usable
            Loaded
              { clauses = Clauses {macro = toGlobal e, clauses = cs},
                binders =
                  bindingSpans (concatMap (clauseEvents . (.match)) parsed)
              }
        Nothing
          | null held, all missingTable bad -> Problems (map atUse bad)
          -- It read in its own module, against the same tables.
          | otherwise ->
              bug (vcat (text "a clause does not read again" : map message bad))
  where
    e = n.entity
    dflags = withExtensions extensions ms.ms_hspp_opts
    bug d =
      pprPanic
        "Macrame.Internal.Load.readMacro"
        (vcat [ppr e.home <+> text (occNameString e.occ), d])
    done (s, p) = case s of
      Step h ns b ->
        Just
          Clause
            { patterns = h.patterns,
              names = ns,
              body = b.term,
              source = Just p.stored.text,
              references = LookedUpIn (referencesOf p.stored.references)
            }
      _ -> Nothing
    missingTable d = case d of
      UnknownMacro p | NoTable _ <- p.reason -> True
      _ -> False
    atUse d = case d of
      UnknownMacro p ->
        UnknownMacro MkUnknownMacro {at = n.at, name = p.name, reason = p.reason}
      _ -> d

-- | Parse a stored clause with the extensions given. Left says why it
-- does not parse, or why it is not a clause.
parseClause :: DynFlags -> StoredClause -> Either String Parsed
parseClause dflags c = case unP parseDeclaration st of
  POk st' d
    | isEmptyMessages (getPsErrorMessages st'),
      Just [lm] <- clauseBlock d ->
        case equationOf lm of
          Just eq -> Right Parsed {stored = c, match = lm, equation = eq}
          Nothing -> Left (place ++ " is not a clause")
  _ -> Left (place ++ " does not parse")
  where
    st =
      initParserState
        (initParserOpts dflags)
        (stringToStringBuffer c.text)
        (mkRealSrcLoc (fsLit c.file) c.line c.col)
    place = c.file ++ ":" ++ show c.line

-- | Read the head, name bindings and body of a parsed clause, with the
-- names stored for it, and check the body.
readClause :: TagContext -> IORef TagTable -> Entity -> MacroSort -> Parsed -> IO Step
readClause cx ref e sort p = do
  hv <- readHead headEnv (zipWith Position sort.parameters p.equation.patterns)
  case hv of
    Unreadable ds -> pure (Bad (toList ds))
    Blocked bs -> pure (Held bs)
    Readable h -> case readClauseNames h.variables p.equation of
      Left ds -> pure (Bad (toList ds))
      Right cn -> do
        let vars = scopeVariables cn.scope
        got <- case p.equation.body of
          ExprBody x -> readBodyExpr lookups.tag e.home vars x
          TyBody _ t -> readBodyType lookups.tag e.home vars t
          DeclsBody at ds -> readBodyDecls lookups.tag e.home vars at ds
        case got of
          Rejected ds -> pure (Bad (toList ds))
          Got t -> do
            let env =
                  Env
                    { lookups,
                      macro = storedMacro cx ref res,
                      -- See Note [Loading macros].
                      typeName = \_ -> pure TypeDeferred,
                      scope = cn.scope,
                      here = e.home,
                      -- Checked in its own module.
                      fallible = \_ -> pure False,
                      -- Reported in its own module.
                      unused = \_ -> pure (),
                      -- Checked in its own module.
                      localNames = Set.empty,
                      shown = shownIn
                    }
            v <- checkBody env (writing p.equation.body) (mkRdrUnqual e.occ) sort.result t
            pure $ case v of
              Readable s -> Step h cn.bindings s
              Unreadable ds -> Bad (toList ds)
              Blocked bs -> Held bs
  where
    res = storedResolver p.stored.names
    lookups =
      Lookups
        { tag = tagLookupWith cx ref res,
          constructor = constructorLookupWith cx ref res,
          shape = \n t -> do
            learnType cx ref t
            table <- readIORef ref
            pure (readShape table.known (Just (tagAnchor n)) t)
        }
    shownIn s d = Shown (text (snippet (Just p.stored.text) s d))
    headEnv =
      Pattern.Env
        { lookups,
          here = e.home,
          shown = \q -> shownIn (getLocA q) (ppr q)
        }
    writing b = case b of
      TyBody _ _ -> AsType
      _ -> AsExpression

-- | Look a name of a stored clause up in what was stored for it.
storedResolver :: [StoredName] -> LocatedN RdrName -> Resolution
storedResolver ns (L _ r) =
  case [n | n <- ns, n.written == writtenName r, n.space == spaceTag r] of
    n : _ -> Found (storedEntity n)
    [] -> NotInScope

-- | The entity of a stored name.
storedEntity :: StoredName -> Entity
storedEntity n =
  Entity
    { home = mkModule (stringToUnit n.unit) (mkModuleName n.home),
      occ = mkOccName space n.occ
    }
  where
    space = case n.space of
      VarSpace -> varName
      DataSpace -> dataName

-- | A macro name in a stored clause: what it refers to, and its sort.
-- Its module must have a table: a module compiled without one loses
-- the macro. descOf has none: it is known by its entity.
storedMacro ::
  TagContext ->
  IORef TagTable ->
  (LocatedN RdrName -> Resolution) ->
  LocatedN RdrName ->
  IO MacroLookup
storedMacro cx ref res (L l r) = case res (L l (asValue r)) of
  Found e | e == descOfEntity -> do
    v <- importedSort cx ref e
    case v of
      Readable s -> pure (IsMacro e s)
      Unreadable ds -> unreadableMacro cx ref e ds
      Blocked _ -> pure (MacroHeld e.occ)
  Found e -> do
    stored <- fetch cx.env ref e.home
    case stored of
      Nothing -> pure (NoTableIn e.home)
      Just _ -> do
        v <- importedSort cx ref e
        case v of
          Readable s -> pure (IsMacro e s)
          Unreadable ds -> unreadableMacro cx ref e ds
          Blocked _ -> pure (MacroHeld e.occ)
  _ -> pure MacroNotInScope

-- | Whether a table has clauses for a macro of its module.
listsMacro :: Stored -> Entity -> Bool
listsMacro t e = any (\m -> m.name == occNameString e.occ) t.macros

-- | An imported value whose sort doesn't read. Its signature can name a
-- type the plugin can't load, or one of the module being compiled that
-- the source does not declare: that is the error, if the value is a
-- macro, or if its module has no table to tell. Else it is not a
-- macro.
unreadableMacro ::
  TagContext -> IORef TagTable -> Entity -> NonEmpty Diagnostic -> IO MacroLookup
unreadableMacro cx ref e ds = case mapMaybe unreadable (toList ds) of
  [] -> pure NotMacro
  r : _ -> do
    stored <- fetch cx.env ref e.home
    pure $ if maybe True (`listsMacro` e) stored then MacroUnreadable r else NotMacro
  where
    unreadable d = case d of
      MalformedSignature p -> case p.problem of
        Unloadable n -> Just (SortUnreadable n)
        NotInSource g -> Just (TypeNotInSource g)
        _ -> Nothing
      _ -> Nothing

-- * Dependencies

-- | The files of some modules that exist: interface and source. The
-- module being compiled is left out. For a module this one imports
-- with @{-# SOURCE #-}@, only its boot file: the module itself is
-- compiled later.
dependencyFiles :: HscEnv -> ModSummary -> Set Module -> IO [FilePath]
dependencyFiles env ms mods = do
  files <- traverse filesOf (Set.toList (Set.delete ms.ms_mod mods))
  filterM exists (concat files)
  where
    boots = [unLoc n | n <- ms_home_srcimps ms]
    filesOf m = do
      loc <- moduleLocation env m
      pure $ case loc of
        Nothing -> []
        Just l
          | isHomeModule env m,
            moduleName m `elem` boots ->
              -- The source file with GHC's boot suffix.
              [f ++ "-boot" | Just f <- [ml_hs_file l]]
          | otherwise -> ml_hi_file l : maybeToList (ml_hs_file l)
    exists f = isJust <$> modificationTimeIfExists f
