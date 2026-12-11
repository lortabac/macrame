-- | Reading the heads of every ready macro of a module.
module Macrame.Internal.Heads
  ( -- * Reading heads
    MacroHeads (..),
    ReadHeads (..),
    readHeads,
  )
where

import Data.Foldable (toList)
import Data.IORef (IORef, readIORef)
import Data.List.NonEmpty (NonEmpty)
import GHC.Data.StringBuffer (len, lexemeToString)
import GHC.Parser.Annotation (getLocA)
import GHC.Types.Name.Reader (mkRdrUnqual)
import GHC.Types.SrcLoc (combineSrcSpans)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Utils.Outputable (ppr, text)
import Macrame.Internal.Clause (Definition (..), Equation (..), Signature (..), snippet)
import Macrame.Internal.Coverage
  ( Coverage (..),
    Missing,
    MissingLines (..),
    coverage,
    missingLines,
  )
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    IncompleteMacroClauses (..),
    Shown (..),
  )
import Macrame.Internal.Pattern (Env (..), Head, Lookups (..), Position (..), readHead)
import Macrame.Internal.Resolve (segmentOf)
import Macrame.Internal.Scan (Owned (..))
import Macrame.Internal.Signature
  ( Macros (..),
    ReadyMacro (..),
    SuspendedMacro (..),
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
import Macrame.Internal.Walk (Owner (..))

-- | A macro whose heads all read.
data MacroHeads = MacroHeads
  { macro :: ReadyMacro,
    -- | One per equation, in order.
    heads :: NonEmpty Head,
    -- | Whether the clauses cover every argument.
    coverage :: Coverage
  }

-- | What reading the heads gives.
data ReadHeads = ReadHeads
  { macros :: [MacroHeads],
    -- | Macros with a tag whose type GHC will reject. The blockers are
    -- at the tag.
    suspended :: [SuspendedMacro],
    -- | The errors of the heads, and a warning for each macro that is
    -- not complete.
    diagnostics :: [Owned]
  }

-- | What became of one macro.
data Outcome = Read MacroHeads | Held SuspendedMacro | Failed [Owned]

-- | Read the heads of the ready macros. Their tags resolve in the scope
-- of the macro's signature. The names resolved go to the table.
readHeads :: TagContext -> IORef TagTable -> ModSummary -> Macros -> IO ReadHeads
readHeads cx ref ms ms' = do
  outcomes <- traverse one ms'.ready
  pure
    ReadHeads
      { macros = [h | Read h <- outcomes],
        suspended = [s | Held s <- outcomes],
        diagnostics =
          concat [ds | Failed ds <- outcomes]
            ++ [ owned h.macro (incomplete h.macro m)
               | Read h <- outcomes,
                 Incomplete m <- [h.coverage]
               ]
      }
  where
    source = (\b -> lexemeToString b (len b)) <$> ms.ms_hspp_buf
    one r = do
      let seg = segmentOf cx.splices r.definition.signature.at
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
                here = cx.here,
                shown = \p -> Shown (text (snippet source (getLocA p) (ppr p)))
              }
          readOne eq = readHead env (zipWith Position r.sort.parameters eq.patterns)
      verdicts <- traverse readOne r.definition.equations
      pure $ case sequenceA verdicts of
        Readable hs ->
          Read
            MacroHeads
              { macro = r,
                heads = hs,
                coverage = coverage ms'.shapes r.sort.parameters hs
              }
        Blocked bs -> Held SuspendedMacro {name = r.definition.name, blockers = bs}
        Unreadable ds -> Failed (map (owned r) (toList ds))

-- | A diagnostic of a macro's clauses.
owned :: ReadyMacro -> Diagnostic -> Owned
owned r d = Owned {owner = InClausesOf r.definition.name, diagnostic = d}

-- | The warning for a macro that is not complete. The span covers all
-- the clauses of the macro.
incomplete :: ReadyMacro -> NonEmpty Missing -> Diagnostic
incomplete r ms =
  IncompleteMacroClauses
    MkIncompleteMacroClauses
      { at = foldr1 combineSrcSpans (fmap (.at) r.definition.equations),
        macro = mkRdrUnqual r.definition.name,
        missing = ls.shown,
        rest = ls.rest
      }
  where
    ls = missingLines ms
