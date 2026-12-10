-- | The outermost uses of @expand@ in a module, read as terms.
module Macrame.Internal.Uses
  ( -- * Reading uses
    ReadUses (..),
    readUses,
    isOutermostUse,
  )
where

import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef)
import Data.Map.Strict (Map)
import GHC.Driver.Env (HscEnv)
import GHC.Hs (GhcPs, LHsDecl)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import Macrame.Internal.Diagnostic (Diagnostic)
import Macrame.Internal.Reader (Got (..), readExprUse, readTypeUse)
import Macrame.Internal.Resolve (Resolved, Split (..))
import Macrame.Internal.Scope (Entity, constructorOrigins)
import Macrame.Internal.Signature (Reading (..))
import Macrame.Internal.Sort (ShapeDecl)
import Macrame.Internal.Tags (TagContext (..), TagTable (..), shapesOf, tagLookup)
import Macrame.Internal.Term (Term, tagsIn)
import Macrame.Internal.Walk
  ( Context (..),
    Event (..),
    Region (..),
    What (..),
    Within (..),
  )

-- | What reading the uses gives.
data ReadUses = ReadUses
  { -- | One term per use read without errors.
    uses :: [Term],
    diagnostics :: [Diagnostic],
    -- | Every tag resolved, to compare with GHC.
    resolved :: [Resolved],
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

-- | Read every outermost use, with its tags.
readUses ::
  HscEnv -> ModSummary -> Reading -> Split -> [LHsDecl GhcPs] -> [Event] -> IO ReadUses
readUses env ms reading split decls events = do
  ref <- newIORef TagTable {known = reading.known, resolved = []}
  let cx =
        TagContext
          { env,
            here,
            scopes = reading.scopes,
            splices = split.splices,
            decls,
            origins = constructorOrigins decls
          }
      tags = tagLookup cx ref
      readOne e = case e.what of
        ExprUseEvent u -> Just <$> readExprUse tags here u
        TypeUseEvent u -> Just <$> readTypeUse tags here u
        _ -> pure Nothing
  results <- traverse readOne (filter isOutermostUse events)
  table <- readIORef ref
  let terms = [t | Just (Got t) <- results]
  pure
    ReadUses
      { uses = terms,
        diagnostics = concat [toList ds | Just (Rejected ds) <- results],
        resolved = reverse table.resolved,
        shapes = shapesOf table (concatMap tagsIn terms)
      }
  where
    here = ms.ms_mod
