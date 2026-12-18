-- | Unit tests of the check for names of this module's clauses that a
-- local variable captures.
module Spec.Capture
  ( -- * Tests
    captureTests,
  )
where

import Data.Map.Strict qualified as Map
import GHC.Data.FastString (fsLit)
import GHC.Data.Strict qualified as Strict
import GHC.Types.Name (Name, mkInternalName)
import GHC.Types.Name.Occurrence (mkVarOcc)
import GHC.Types.Name.Reader (mkRdrUnqual)
import GHC.Types.SrcLoc (RealSrcSpan, SrcSpan (..), mkRealSrcLoc, mkRealSrcSpan)
import GHC.Types.Unique (mkUnique)
import GHC.Unit.Module (mkModuleName)
import Macrame.Internal.Capture (Captures (..), Recorded (..), capturesOf)
import Macrame.Internal.Diagnostic
  ( ClauseLine (..),
    Diagnostic (..),
    Expansion (..),
    Frame (..),
    Global (..),
    MacroNameCaptured (..),
  )
import Macrame.Internal.References (OwnLanding (..))
import Macrame.Internal.Term (ClauseRef (..), Written (..))
import Spec.Test (Test (..), Verdict (..))

-- | All the tests.
captureTests :: [Test]
captureTests =
  [ captures "a local of that spelling where it landed" atUse inScope [sumAtUse] (1, 0),
    captures "not at another place" [(other, [local "sum" 1])] inScope [sumAtUse] (0, 1),
    captures "not another spelling" [(use, [local "total" 1])] inScope [sumAtUse] (0, 1),
    captures "not a name in scope nowhere" atUse (const False) [sumAtUse] (0, 1),
    captures
      "only the captured record leaves"
      atUse
      inScope
      [sumAtUse, record "sum" other]
      (1, 1),
    -- The check tells records apart by spelling and location only.
    captures
      "two records of one spelling at one location"
      atUse
      inScope
      [sumAtUse, sumAtUse {landing = (own "sum" use) {written = writtenAt 7}}]
      (2, 0),
    Test "capture: the error says where the local is bound and quotes the name" . pure $
      case capturesOf (Map.fromList atUse) inScope [sumAtUse] of
        Captures {errors = [MacroNameCaptured p], kept = []}
          | p.binder == bindAt,
            Just l <- p.expansion.line,
            l.text == "sum",
            p.expansion.use.at == RealSrcSpan use Strict.Nothing ->
              Passed
        c -> FailedWith (show (length c.errors) ++ " errors")
  ]
  where
    inScope = const True
    atUse = [(use, [local "sum" 1])]
    sumAtUse = record "sum" use
    captures n locals ok rs (errors, left) =
      Test ("capture: " ++ n) . pure $
        let c = capturesOf (Map.fromList locals) ok rs
            ds = c.errors
            rest = c.kept
            counts = show (length ds) ++ " errors, " ++ show (length rest) ++ " kept"
         in if (length ds, length rest) == (errors, left)
              then Passed
              else FailedWith counts

-- | Where the use is, another place, and where the local is bound.
use, other :: RealSrcSpan
use = spanAt 9 9 27
other = spanAt 10 5 23

-- | Where the local variable is bound.
bindAt :: SrcSpan
bindAt = RealSrcSpan (spanAt 9 3 6) Strict.Nothing

-- | A span on one line of Definer.hs: line, start and end column.
spanAt :: Int -> Int -> Int -> RealSrcSpan
spanAt l a b = mkRealSrcSpan (loc a) (loc b)
  where
    loc = mkRealSrcLoc (fsLit "Definer.hs") l

-- | A local variable, bound at 'bindAt'.
local :: String -> Int -> Name
local s u = mkInternalName (mkUnique 'z' (fromIntegral u)) (mkVarOcc s) bindAt

-- | A name of clause sumOf, written at line 6, that landed at a place.
own :: String -> RealSrcSpan -> OwnLanding
own s at =
  OwnLanding {name = mkRdrUnqual (mkVarOcc s), written = writtenAt 18, landedIn = at}

-- | Where a name was written in clause sumOf, at a column of line 6.
writtenAt :: Int -> Written
writtenAt c =
  Written
    { clause = ClauseRef "sumOf" 0,
      at = RealSrcSpan (spanAt 6 c (c + 3)) Strict.Nothing,
      clauseText = Nothing
    }

-- | A record of a name of sumOf that landed at a place.
record :: String -> RealSrcSpan -> Recorded
record s at =
  Recorded
    { landing = own s at,
      chain =
        [ Frame
            { macro = Global {home = mkModuleName "Definer", name = mkVarOcc "sumOf"},
              at = RealSrcSpan at Strict.Nothing
            }
        ]
    }
