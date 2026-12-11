-- | The outermost uses of @expand@ in a module, read as terms.
module Macrame.Internal.Uses
  ( -- * Reading uses
    ReadUses (..),
    readUses,
    isOutermostUse,
  )
where

import Data.Foldable (toList)
import Data.IORef (IORef, readIORef)
import Data.Map.Strict (Map)
import GHC.Parser.Annotation (getLocA)
import Macrame.Internal.Diagnostic (Diagnostic)
import Macrame.Internal.Reader (Got (..), readExprUse, readTypeUse)
import Macrame.Internal.Resolve (segmentOf)
import Macrame.Internal.Scope (Entity)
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
        ExprUseEvent u -> Just <$> readExprUse tags cx.here u
        TypeUseEvent u -> Just <$> readTypeUse tags cx.here u
        _ -> pure Nothing
  results <- traverse readOne (filter isOutermostUse events)
  table <- readIORef ref
  let terms = [t | Just (Got t) <- results]
  pure
    ReadUses
      { uses = terms,
        diagnostics = concat [toList ds | Just (Rejected ds) <- results],
        shapes = shapesOf table (concatMap tagsIn terms)
      }
