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
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Utils.Outputable (ppr, text)
import Macrame.Internal.Clause (Definition (..), Equation (..), Signature (..), snippet)
import Macrame.Internal.Diagnostic (Diagnostic, Shown (..))
import Macrame.Internal.Pattern (Env (..), Head, Lookups (..), Position (..), readHead)
import Macrame.Internal.Resolve (segmentOf)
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

-- | A macro whose heads all read.
data MacroHeads = MacroHeads
  { macro :: ReadyMacro,
    -- | One per equation, in order.
    heads :: NonEmpty Head
  }

-- | What reading the heads gives.
data ReadHeads = ReadHeads
  { macros :: [MacroHeads],
    -- | Macros with a tag whose type GHC will reject. The blockers are
    -- at the tag.
    suspended :: [SuspendedMacro],
    diagnostics :: [Diagnostic]
  }

-- | What became of one macro.
data Outcome = Read MacroHeads | Held SuspendedMacro | Failed [Diagnostic]

-- | Read the heads of the ready macros. Their tags resolve in the scope
-- of the macro's signature. The names resolved go to the table.
readHeads :: TagContext -> IORef TagTable -> ModSummary -> Macros -> IO ReadHeads
readHeads cx ref ms ms' = do
  outcomes <- traverse one ms'.ready
  pure
    ReadHeads
      { macros = [h | Read h <- outcomes],
        suspended = [s | Held s <- outcomes],
        diagnostics = concat [ds | Failed ds <- outcomes]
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
        Readable hs -> Read MacroHeads {macro = r, heads = hs}
        Blocked bs -> Held SuspendedMacro {name = r.definition.name, blockers = bs}
        Unreadable ds -> Failed (toList ds)
