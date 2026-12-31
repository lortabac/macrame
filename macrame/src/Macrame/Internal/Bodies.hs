-- | Reading the bodies of the macros of a module, and checking them
-- against the results of their signatures.
module Macrame.Internal.Bodies
  ( -- * Reading bodies
    MacroBody (..),
    ClauseBody (..),
    ReadBodies (..),
    readBodies,
    clauseTable,

    -- * Internal

    -- | Exported for the unit tests.
    Outcome (..),
    judge,
  )
where

import Data.Foldable (toList)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Data.StringBuffer (len, lexemeToString)
import GHC.Types.Name.Occurrence (OccName, occNameString)
import GHC.Types.Name.Reader (mkRdrUnqual)
import GHC.Unit.Module (Module)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Utils.Outputable (text)
import Macrame.Internal.Check (Env (..), checkBody)
import Macrame.Internal.Clause
  ( Body (..),
    Definition (..),
    Equation (..),
    Group,
    Signature (..),
    snippet,
  )
import Macrame.Internal.Coverage (canFail)
import Macrame.Internal.Describe (typeLookup)
import Macrame.Internal.Diagnostic (Diagnostic (..), Shown (..))
import Macrame.Internal.Expand (Clause (..), Clauses (..), Table)
import Macrame.Internal.Heads (MacroHeads (..), ReadHeads (..))
import Macrame.Internal.Hygiene
  ( locallyBound,
    scopingOf,
    spreadClashes,
    strayReads,
    typeArgumentsOf,
    unusedLocals,
  )
import Macrame.Internal.Lookup (localMacroName, macroLookup)
import Macrame.Internal.Names
  ( ClauseNames (..),
    NameBindings,
    noNameBindings,
    readClauseNames,
    scopeVariables,
    unusedParameters,
  )
import Macrame.Internal.Pattern (Head (..), Lookups (..), Pattern (..))
import Macrame.Internal.Reader
  ( Got (..),
    TagLookup (..),
    readBodyDecls,
    readBodyExpr,
    readBodyType,
  )
import Macrame.Internal.References (BodyNames (..))
import Macrame.Internal.Resolve (segmentOf)
import Macrame.Internal.Scan (Owned (..))
import Macrame.Internal.Scope (Entity (..), toGlobal)
import Macrame.Internal.Signature
  ( Blocker,
    Macros,
    ReadyMacro (..),
    SuspendedMacro (..),
    Verdict (..),
    readShape,
    shapesFrom,
    sortShapes,
  )
import Macrame.Internal.Sort (MacroSort (..))
import Macrame.Internal.Suspend (Edge (..))
import Macrame.Internal.Tags
  ( TagContext (..),
    TagTable (..),
    constructorLookup,
    learnType,
    tagAnchor,
    tagLookup,
  )
import Macrame.Internal.Term (ClauseRef (..), Sorted (..), WrittenAs (..))
import Macrame.Internal.Walk (Owner (..))

-- | A macro whose bodies all read and check.
data MacroBody = MacroBody
  { heads :: MacroHeads,
    -- | One per equation, in order.
    bodies :: NonEmpty ClauseBody
  }

-- | One equation that read and checked: its name bindings and its body.
data ClauseBody = ClauseBody {names :: NameBindings, body :: Sorted}

-- | What reading the bodies gives.
data ReadBodies = ReadBodies
  { macros :: [MacroBody],
    -- | Macros with a body that is blocked. See Note [Suspension] in
    -- "Macrame.Internal.Signature".
    suspended :: [SuspendedMacro],
    diagnostics :: [Owned],
    -- | Local macros that each body expands or names, as seen by the
    -- check.
    edges :: [Edge]
  }

-- | What became of one equation.
data Outcome
  = Checked Sorted
  | -- | Its macro is suspended, for these reasons.
    Suspends (NonEmpty Blocker)
  | Failed [Owned]

-- | What a check gives. A blocked check suspends the macro.
judge :: OccName -> Verdict Sorted -> Outcome
judge m v = case v of
  Readable s -> Checked s
  Blocked bs -> Suspends bs
  Unreadable ds -> Failed [Owned (InClausesOf m) d | d <- toList ds]

-- | One equation read: its warnings, what became of it, and its name
-- bindings.
data EquationRead = EquationRead
  { warnings :: [Owned],
    outcome :: Outcome,
    names :: NameBindings
  }

-- | What became of one macro.
data MacroResult = MacroResult
  { diagnostics :: [Owned],
    -- | Only when every body was checked.
    body :: Maybe MacroBody,
    -- | When some body is blocked.
    suspended :: Maybe SuspendedMacro,
    -- | Local macros the bodies expand or name, as seen by the check.
    edges :: [Edge]
  }

-- | Read and check the body of each equation of the macros whose heads
-- read. Tags and macro names resolve in the scope of the macro's
-- signature. The names resolved go to the table.
--
-- Some bodies are left alone, with no message:
--
-- - those of a macro that owns an error the walk found (in the
--   diagnostics given): that error comes first;
-- - a body that involves a suspended macro (in the set given), or has a
--   metadata tag whose type GHC will reject: its macro is suspended.
--   Tags in loops are read during the check: a blocked one wins over
--   the check's errors.
--
-- A clause's name bindings are read first: an error there stops it.
-- Then its unused head variables and placeholders are reported, even if
-- the body check fails, and so are the unused loop variables and
-- placeholders of loops the check reached. The unused local binders of
-- a body are reported only if it checks. Two Spreads of one fresh list,
-- and a read outside the scope of its Spread, are also reported only if
-- the body checks, and then it fails.
--
-- A local binder is accepted only at @Expr@: the check gets the places
-- of the local names, from the body as read.
--
-- A macro gets its bodies only when every body was checked.
readBodies ::
  TagContext ->
  IORef TagTable ->
  ModSummary ->
  Macros ->
  [Group] ->
  Set OccName ->
  [Owned] ->
  ReadHeads ->
  IO ReadBodies
readBodies cx ref ms macros groups held scanned heads = do
  results <- traverse one [h | h <- heads.macros, not (ownsError h)]
  pure
    ReadBodies
      { macros = [b | MacroResult {body = Just b} <- results],
        suspended = [s | MacroResult {suspended = Just s} <- results],
        diagnostics = concatMap (.diagnostics) results,
        edges = concatMap (.edges) results
      }
  where
    source = (\b -> lexemeToString b (len b)) <$> ms.ms_hspp_buf
    -- The flags of the module that defines the macros.
    typeArguments = typeArgumentsOf ms.ms_hspp_opts
    ownsError h = any (owns h.macro.definition.name) scanned
    owns n o = case o.owner of
      InClausesOf m -> m == n
      _ -> False
    one h = do
      named <- newIORef []
      let r = h.macro
          name = r.definition.name
          seg = segmentOf cx.splices r.definition.signature.at
          env tags scope warned =
            Env
              { lookups =
                  Lookups
                    { tag = tags,
                      constructor = constructorLookup cx ref seg,
                      shape = \n e -> do
                        learnType cx ref e
                        table <- readIORef ref
                        pure (readShape table.known (Just (tagAnchor n)) e)
                    },
                macro = \n -> do
                  modifyIORef' named (n :)
                  macroLookup cx ref macros groups held seg n,
                typeName = typeLookup cx ref seg,
                scope,
                here = cx.here,
                -- The table is read after the pattern: reading it
                -- learned its shapes.
                fallible = \p -> do
                  table <- readIORef ref
                  pure (canFail (shapesFrom table.known (sortShapes p.sort)) p),
                unused = \u -> modifyIORef' warned (UnusedMacroParameter u :),
                -- Set once the body is read.
                localNames = Set.empty,
                shown = \s d -> Shown (text (snippet source s d))
              }
          macro = mkRdrUnqual name
          owned d = Owned {owner = InClausesOf name, diagnostic = d}
          equation eq hd = case readClauseNames hd.variables eq of
            Left ds ->
              pure
                EquationRead
                  { warnings = [],
                    outcome = Failed (map owned (toList ds)),
                    names = noNameBindings
                  }
            Right cn -> do
              warned <- newIORef []
              o <- body eq cn warned
              loops <- readIORef warned
              let unused = unusedParameters hd.occurrences cn.bindings eq.body
                  locals = case o of
                    Checked s -> unusedLocals typeArguments macro s.term
                    _ -> []
              pure
                EquationRead
                  { warnings = map owned (unused ++ reverse loops ++ locals),
                    outcome = o,
                    names = cn.bindings
                  }
          body eq cn warned = do
            found <- newIORef []
            let vars = scopeVariables cn.scope
                tags n = do
                  l <- tagLookup cx ref seg n
                  case l of
                    IsTag _ t -> modifyIORef' found ((n, t) :)
                    _ -> pure ()
                  pure l
            got <- case eq.body of
              ExprBody e -> readBodyExpr tags cx.here vars e
              TyBody _ t -> readBodyType tags cx.here vars t
              DeclsBody at ds -> readBodyDecls tags cx.here vars at ds
            -- A tag whose type GHC will reject suspends the macro,
            -- like in the head check.
            let blocked = do
                  table <- readIORef ref
                  tagged <- readIORef found
                  pure
                    [ b
                    | (n, t) <- reverse tagged,
                      Blocked bs <- [readShape table.known (Just (tagAnchor n)) t],
                      b <- toList bs
                    ]
            before <- blocked
            case (nonEmpty before, got) of
              (Just bs, _) -> pure (Suspends bs)
              (Nothing, Rejected ds) -> pure (Failed (map owned (toList ds)))
              (Nothing, Got t) -> do
                let locals = locallyBound (scopingOf typeArguments t)
                    env' = (env tags cn.scope warned) {localNames = locals}
                v <- checkBody env' w macro r.sort.result t
                after <- blocked
                pure $ case nonEmpty after of
                  Just bs -> Suspends bs
                  Nothing -> checkFreshLists (judge name v)
                where
                  w = writing eq.body
                  -- A fresh list can be the operand of only one Spread,
                  -- and is read in the scope of that pattern.
                  checkFreshLists o = case o of
                    Checked s
                      | d : ds <- spreadClashes sc ++ strayReads sc ->
                          Failed (map owned (d : ds))
                      where
                        sc = scopingOf typeArguments s.term
                    _ -> o
      results <-
        sequenceA (zipWith equation (toList r.definition.equations) (toList h.heads))
      written <- readIORef named
      let outcomes = map (.outcome) results
          checked =
            [ ClauseBody {names = e.names, body = s}
            | e <- results,
              Checked s <- [e.outcome]
            ]
          complete = length checked == length outcomes
          blockers = concat [toList bs | Suspends bs <- outcomes]
      pure
        MacroResult
          { diagnostics = concat [e.warnings ++ failed e.outcome | e <- results],
            body = if complete then MacroBody h <$> nonEmpty checked else Nothing,
            suspended = SuspendedMacro name <$> nonEmpty blockers,
            edges =
              [Edge name o | n <- reverse written, Just o <- [localMacroName cx seg n]]
          }

-- | The diagnostics of an equation that failed.
failed :: Outcome -> [Owned]
failed o = case o of
  Failed ds -> ds
  _ -> []

-- | How a body is written.
writing :: Body -> WrittenAs
writing b = case b of
  TyBody _ _ -> AsType
  _ -> AsExpression

-- | The table of a module's macros, with the module's source for
-- quoted lines.
clauseTable :: Module -> Maybe String -> [MacroBody] -> Table
clauseTable here source bodies =
  Map.fromList
    [ (e, Clauses {macro = toGlobal e, clauses = NonEmpty.zipWith (clause n) indexes cs})
    | b <- bodies,
      let n = b.heads.macro.definition.name
          e = Entity here n
          cs = NonEmpty.zip b.heads.heads b.bodies
    ]
  where
    indexes = 0 :| [1 ..]
    clause n i (h, c) =
      Clause
        { patterns = h.patterns,
          names = c.names,
          body = c.body.term,
          source,
          -- Names stay as written here. The index is the clause's
          -- place in the macro, from 0, as in the body lookups.
          references = OwnClause (ClauseRef (occNameString n) i)
        }
