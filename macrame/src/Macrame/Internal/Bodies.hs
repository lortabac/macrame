-- | Reading the bodies of the macros of a module, and checking them
-- against the results of their signatures.
module Macrame.Internal.Bodies
  ( -- * Reading bodies
    MacroBody (..),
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
import GHC.Data.StringBuffer (len, lexemeToString)
import GHC.Types.Name.Occurrence (OccName)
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
    readable,
    snippet,
  )
import Macrame.Internal.Diagnostic (Shown (..))
import Macrame.Internal.Expand (Clause (..), Clauses (..), Table)
import Macrame.Internal.Heads (MacroHeads (..), ReadHeads (..))
import Macrame.Internal.Lookup (localMacroName, macroLookup)
import Macrame.Internal.Pattern (Head (..), Lookups (..), Variable (..))
import Macrame.Internal.Reader
  ( Got (..),
    TagLookup (..),
    readBodyDecls,
    readBodyExpr,
    readBodyType,
  )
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
  )
import Macrame.Internal.Sort (MacroSort (..), Result (..))
import Macrame.Internal.Suspend (Edge (..))
import Macrame.Internal.Tags
  ( TagContext (..),
    TagTable (..),
    constructorLookup,
    tagAnchor,
    tagLookup,
  )
import Macrame.Internal.Term (Sorted (..), WrittenAs (..))
import Macrame.Internal.Walk (Owner (..))

-- | A macro whose bodies all read and check.
data MacroBody = MacroBody
  { heads :: MacroHeads,
    -- | One per equation, in order.
    bodies :: NonEmpty Sorted
  }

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
  | -- | Not read: it has a loop word or a @where@ part.
    Skipped
  | -- | Its macro is suspended, for these reasons.
    Suspends (NonEmpty Blocker)
  | Failed [Owned]

-- | What a check gives. A blocked check suspends the macro.
judge :: OccName -> Verdict Sorted -> Outcome
judge m v = case v of
  Readable s -> Checked s
  Blocked bs -> Suspends bs
  Unreadable ds -> Failed [Owned (InClausesOf m) d | d <- toList ds]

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
-- - a body with a loop word (each, spread, Each, Spread): loops are
--   skipped;
-- - a clause with a @where@ part: its names are not variables of the
--   body, so they are skipped too;
-- - a body that involves a suspended macro (in the set given), or has a
--   metadata tag whose type GHC will reject: its macro is suspended.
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
    ownsError h = any (owns h.macro.definition.name) scanned
    owns n o = case o.owner of
      InClausesOf m -> m == n
      _ -> False
    one h = do
      named <- newIORef []
      let r = h.macro
          name = r.definition.name
          seg = segmentOf cx.splices r.definition.signature.at
          env tags vars =
            Env
              { lookups =
                  Lookups
                    { tag = tags,
                      constructor = constructorLookup cx ref seg,
                      shape = \n e -> do
                        table <- readIORef ref
                        pure (readShape table.known (Just (tagAnchor n)) e)
                    },
                macro = \n -> do
                  modifyIORef' named (n :)
                  macroLookup cx ref macros groups held seg n,
                variables = vars,
                shown = \s d -> Shown (text (snippet source s d))
              }
          macro = mkRdrUnqual name
          owned d = Owned {owner = InClausesOf name, diagnostic = d}
          equation eq hd
            | not (readable eq) = pure Skipped
            | otherwise = do
                found <- newIORef []
                let vars = fmap (.sort) hd.variables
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
                table <- readIORef ref
                tagged <- readIORef found
                let blocked =
                      [ b
                      | (n, t) <- reverse tagged,
                        Blocked bs <- [readShape table.known (Just (tagAnchor n)) t],
                        b <- toList bs
                      ]
                case (nonEmpty blocked, got) of
                  (Just bs, _) -> pure (Suspends bs)
                  (Nothing, Rejected ds) -> pure (Failed (map owned (toList ds)))
                  (Nothing, Got t) ->
                    judge name <$> checkBody (env tags vars) w macro r.sort.result t
                    where
                      w = writing eq.body
      outcomes <-
        sequenceA (zipWith equation (toList r.definition.equations) (toList h.heads))
      written <- readIORef named
      let checked = [s | Checked s <- outcomes]
          complete = length checked == length outcomes
          blockers = concat [toList bs | Suspends bs <- outcomes]
      pure
        MacroResult
          { diagnostics = concat [ds | Failed ds <- outcomes],
            body = if complete then MacroBody h <$> nonEmpty checked else Nothing,
            suspended = SuspendedMacro name <$> nonEmpty blockers,
            edges =
              [Edge name o | n <- reverse written, Just o <- [localMacroName cx seg n]]
          }

-- | How a body is written.
writing :: Body -> WrittenAs
writing b = case b of
  TyBody _ _ -> AsType
  _ -> AsExpression

-- | The table of a module's macros, with the module's source for
-- quoted lines. Only macros that return a term: declaration macros
-- can't be expanded yet.
clauseTable :: Module -> Maybe String -> [MacroBody] -> Table
clauseTable here source bodies =
  Map.fromList
    [ (e, Clauses {macro = toGlobal e, clauses = NonEmpty.zipWith clause hs b.bodies})
    | b <- bodies,
      Returns _ <- [b.heads.macro.sort.result],
      let e = Entity here b.heads.macro.definition.name
          hs = b.heads.heads
    ]
  where
    clause h s = Clause {patterns = h.patterns, body = s.term, source}
