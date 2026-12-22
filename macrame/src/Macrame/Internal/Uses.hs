-- | The outermost uses of @expand@ in a module, read as terms and
-- checked.
module Macrame.Internal.Uses
  ( -- * Reading uses
    ReadUses (..),
    readUses,
    isOutermostUse,

    -- * Checking uses
    CheckedUses (..),
    checkUses,
  )
where

import Data.Data (Data, gmapQ)
import Data.Foldable (toList)
import Data.IORef (IORef, readIORef)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Typeable (cast)
import GHC.Data.StringBuffer (len, lexemeToString)
import GHC.Hs (GhcPs, LHsDecl)
import GHC.Parser.Annotation (getLocA)
import GHC.Types.Name.Occurrence (OccName)
import GHC.Types.SrcLoc (SrcSpan)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Utils.Outputable (text)
import Macrame.Internal.Check (Env (..), UsePlace (..), checkUse)
import Macrame.Internal.Clause (Group, snippet)
import Macrame.Internal.Describe (typeLookup)
import Macrame.Internal.Diagnostic (Diagnostic, Shown (..))
import Macrame.Internal.Lookup (macroLookup)
import Macrame.Internal.Names (emptyScope)
import Macrame.Internal.Pattern (Lookups (..))
import Macrame.Internal.Reader (Got (..), readExprUse, readTypeUse)
import Macrame.Internal.Resolve (segmentOf)
import Macrame.Internal.Scan (Owned (..))
import Macrame.Internal.Scope (Entity)
import Macrame.Internal.Signature (Macros, Verdict (..), readShape)
import Macrame.Internal.Sort (ShapeDecl)
import Macrame.Internal.Tags
  ( TagContext (..),
    TagTable (..),
    constructorLookup,
    shapesOf,
    tagAnchor,
    tagLookup,
  )
import Macrame.Internal.Term
  ( Node (..),
    Sorted,
    Term (..),
    Use (..),
    WrittenAs (..),
    noSyntaxInside,
    tagsIn,
  )
import Macrame.Internal.Walk
  ( Context (..),
    Event (..),
    ExprUse (..),
    Region (..),
    What (..),
    Within (..),
    lineUse,
  )

-- | What reading the uses gives.
data ReadUses = ReadUses
  { -- | One term per use read without errors.
    uses :: [Term],
    -- | Owned by the use.
    diagnostics :: [Owned],
    -- | The shapes of the tags, and what their fields reach.
    shapes :: Map Entity ShapeDecl
  }

-- | Whether an event is an outermost use: a use in ordinary code, not
-- inside another one. Uses nested in it are read as parts of its
-- arguments; uses in macro clauses are not read here.
isOutermostUse :: Event -> Bool
isOutermostUse e = case (e.context.region, e.context.within, e.what) of
  (OrdinaryCode, Free, ExprUseEvent _) -> True
  (OrdinaryCode, Free, TypeUseEvent _) -> True
  _ -> False

-- | Read every outermost use, with its tags. Each tag resolves in
-- the scope where it is written. The names resolved go to the table.
readUses :: TagContext -> IORef TagTable -> [Event] -> IO ReadUses
readUses cx ref events = do
  let tags n = tagLookup cx ref (segmentOf cx.splices (getLocA n)) n
      readOne e = case e.what of
        ExprUseEvent u -> Just . (e.context.owner,) <$> readExprUse tags cx.here u
        TypeUseEvent u -> Just . (e.context.owner,) <$> readTypeUse tags cx.here u
        _ -> pure Nothing
  results <- traverse readOne (filter isOutermostUse events)
  table <- readIORef ref
  let terms = [t | Just (_, Got t) <- results]
  pure
    ReadUses
      { uses = terms,
        diagnostics =
          [Owned o d | Just (o, Rejected ds) <- results, d <- toList ds],
        shapes = shapesOf table (concatMap tagsIn terms)
      }

-- | What checking the uses gives.
data CheckedUses = CheckedUses
  { -- | One per use that checks.
    uses :: [Sorted],
    diagnostics :: [Diagnostic],
    -- | The uses whose check was blocked: a tag whose shape GHC will
    -- reject, or a macro, local or imported, that is suspended. They
    -- get stand-ins: see Note [Stand-ins] in "Macrame.Internal.Expand".
    held :: [SrcSpan]
  }

-- | Check each use read: its macro, its arguments, and its result
-- against where it stands. Names and tags resolve in the scope where
-- the use is written. A use whose span is in the list given is held:
-- it is not checked at all. A use whose check is blocked (it names a
-- suspended macro, in the set given, or has a tag GHC will reject) is
-- held too, with no message. Held uses get stand-ins.
--
-- A naked line of declarations (a use as a top-level line, or as a
-- line of a @[d| |]@ quotation) must give declarations.
checkUses ::
  TagContext ->
  IORef TagTable ->
  ModSummary ->
  Macros ->
  [Group] ->
  Set OccName ->
  [SrcSpan] ->
  [LHsDecl GhcPs] ->
  ReadUses ->
  IO CheckedUses
checkUses cx ref ms macros groups held heldAt decls used = do
  let checked = [t | t <- used.uses, t.at `notElem` heldAt]
  verdicts <- traverse one checked
  pure
    CheckedUses
      { uses = [s | Readable s <- verdicts],
        diagnostics = concat [toList ds | Unreadable ds <- verdicts],
        held = [t.at | (t, Blocked _) <- zip checked verdicts]
      }
  where
    source = (\b -> lexemeToString b (len b)) <$> ms.ms_hspp_buf
    lines' = lineSpans decls
    one t = do
      let seg = segmentOf cx.splices t.at
          env =
            Env
              { lookups =
                  Lookups
                    { tag = tagLookup cx ref seg,
                      constructor = constructorLookup cx ref seg,
                      shape = \n e -> do
                        table <- readIORef ref
                        pure (readShape table.known (Just (tagAnchor n)) e)
                    },
                macro = macroLookup cx ref macros groups held seg,
                typeName = typeLookup cx ref seg,
                scope = emptyScope,
                here = cx.here,
                -- Module code has no loops.
                fallible = \_ -> pure False,
                unused = \_ -> pure (),
                -- Module code has no local binders of a body.
                localNames = Set.empty,
                shown = \s d -> Shown (text (snippet source s d))
              }
      checkUse env (placeOf t) t
    placeOf t
      | t.at `elem` lines' = UseAsLine
      | Use u <- t.node, AsType <- u.written = UseInType
      | otherwise = UseInExpression

-- | The spans of the naked lines that are uses, anywhere: at the top
-- level, or in a quotation of declarations. A line in @$(..)@ is an
-- expression.
lineSpans :: (Data a) => a -> [SrcSpan]
lineSpans x = case cast x of
  Just d -> lineOf d ++ inside
  Nothing
    | noSyntaxInside x -> []
    | otherwise -> inside
  where
    inside = concat (gmapQ lineSpans x)

-- | The span of a declaration that is a naked line and a use.
lineOf :: LHsDecl GhcPs -> [SrcSpan]
lineOf d = [u.at | Just u <- [lineUse d]]
