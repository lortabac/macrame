-- | Reading the bodies of the macros of a module, and checking them
-- against the results of their signatures.
module Macrame.Internal.Bodies
  ( -- * Reading bodies
    MacroBody (..),
    ReadBodies (..),
    readBodies,
  )
where

import Data.Data (Data, gmapQ)
import Data.Foldable (toList)
import Data.IORef (IORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Typeable (cast)
import GHC.Data.StringBuffer (len, lexemeToString)
import GHC.Hs (eqEmptyLocalBinds)
import GHC.Parser.Annotation (LocatedN)
import GHC.Types.Name.Occurrence (OccName)
import GHC.Types.Name.Reader (RdrName, mkRdrUnqual)
import GHC.Types.SrcLoc (unLoc)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Utils.Outputable (text)
import Macrame.Internal.Check (Env (..), checkBody)
import Macrame.Internal.Clause
  ( Body (..),
    Definition (..),
    Equation (..),
    Group,
    Signature (..),
    loopWordOf,
    snippet,
  )
import Macrame.Internal.Diagnostic (Shown (..))
import Macrame.Internal.Heads (MacroHeads (..), ReadHeads (..))
import Macrame.Internal.Lookup (macroLookup)
import Macrame.Internal.Pattern (Head (..), Lookups (..), Variable (..))
import Macrame.Internal.Reader (Got (..), readBodyDecls, readBodyExpr, readBodyType)
import Macrame.Internal.Resolve (segmentOf)
import Macrame.Internal.Scan (Owned (..))
import Macrame.Internal.Signature
  ( Macros,
    ReadyMacro (..),
    Verdict (..),
    readShape,
  )
import Macrame.Internal.Sort (MacroSort (..))
import Macrame.Internal.Tags
  ( TagContext (..),
    TagTable (..),
    constructorLookup,
    tagAnchor,
    tagLookup,
  )
import Macrame.Internal.Term (Sorted, WrittenAs (..), noSyntaxInside)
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
    diagnostics :: [Owned]
  }

-- | What became of one equation.
data Outcome = Checked Sorted | Skipped | Held | Failed [Owned]

-- | What became of one macro.
data MacroResult = MacroResult
  { diagnostics :: [Owned],
    -- | Only when every body was checked.
    body :: Maybe MacroBody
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
-- - a body that names a suspended macro (in the set given): GHC
--   reports the signature.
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
        diagnostics = concatMap (.diagnostics) results
      }
  where
    source = (\b -> lexemeToString b (len b)) <$> ms.ms_hspp_buf
    ownsError h = any (owns h.macro.definition.name) scanned
    owns n o = case o.owner of
      InClausesOf m -> m == n
      _ -> False
    one h = do
      let r = h.macro
          name = r.definition.name
          seg = segmentOf cx.splices r.definition.signature.at
          tags = tagLookup cx ref seg
          env vars =
            Env
              { lookups =
                  Lookups
                    { tag = tags,
                      constructor = constructorLookup cx ref seg,
                      shape = \n e -> do
                        table <- readIORef ref
                        pure (readShape table.known (Just (tagAnchor n)) e)
                    },
                macro = macroLookup cx ref macros groups held seg,
                variables = vars,
                shown = \s d -> Shown (text (snippet source s d))
              }
          macro = mkRdrUnqual name
          owned d = Owned {owner = InClausesOf name, diagnostic = d}
          equation eq hd
            | hasLoopWord eq.body = pure Skipped
            | not (eqEmptyLocalBinds eq.binds) = pure Skipped
            | otherwise = do
                let vars = fmap (.sort) hd.variables
                got <- case eq.body of
                  ExprBody e -> readBodyExpr tags cx.here vars e
                  TyBody _ t -> readBodyType tags cx.here vars t
                  DeclsBody at ds -> readBodyDecls tags cx.here vars at ds
                case got of
                  Rejected ds -> pure (Failed (map owned (toList ds)))
                  Got t -> do
                    v <- checkBody (env vars) (writing eq.body) macro r.sort.result t
                    pure $ case v of
                      Readable s -> Checked s
                      Unreadable ds -> Failed (map owned (toList ds))
                      Blocked _ -> Held
      outcomes <-
        sequenceA (zipWith equation (toList r.definition.equations) (toList h.heads))
      let checked = [s | Checked s <- outcomes]
          complete = length checked == length outcomes
      pure
        MacroResult
          { diagnostics = concat [ds | Failed ds <- outcomes],
            body = if complete then MacroBody h <$> nonEmpty checked else Nothing
          }

-- | How a body is written.
writing :: Body -> WrittenAs
writing b = case b of
  TyBody _ _ -> AsType
  _ -> AsExpression

-- | Whether a body has a loop word anywhere.
hasLoopWord :: Body -> Bool
hasLoopWord b = case b of
  ExprBody e -> any isLoopWord (names e)
  TyBody _ t -> any isLoopWord (names t)
  DeclsBody _ ds -> any isLoopWord (names ds)
  where
    isLoopWord n = isJust (loopWordOf (unLoc n))

-- | Every name inside.
names :: (Data a) => a -> [LocatedN RdrName]
names x = case cast x of
  Just n -> [n]
  Nothing
    | noSyntaxInside x -> []
    | otherwise -> concat (gmapQ names x)
