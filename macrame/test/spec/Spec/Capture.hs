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
import GHC.Types.Name (mkInternalName)
import GHC.Types.Name.Occurrence (mkVarOcc)
import GHC.Types.Name.Reader (mkRdrUnqual)
import GHC.Types.SrcLoc
  ( BufPos (..),
    BufSpan (..),
    RealSrcSpan,
    SrcSpan (..),
    mkRealSrcLoc,
    mkRealSrcSpan,
    noSrcSpan,
    removeBufSpan,
  )
import GHC.Types.Unique (mkUnique)
import GHC.Unit.Module (mkModuleName)
import Macrame.Internal.Capture
  ( Captures (..),
    Local (..),
    Recorded (..),
    Waiting (..),
    capturesOf,
  )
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
  [ captures
      "a local of that spelling where it landed"
      atUse
      inScope
      []
      [sumAtUse]
      (1, 0, 0),
    captures
      "not at another place"
      [(other, [local "sum" 1])]
      inScope
      []
      [sumAtUse]
      (0, 1, 0),
    captures
      "not another spelling"
      [(use, [local "total" 1])]
      inScope
      []
      [sumAtUse]
      (0, 1, 0),
    -- The record waits: a later group may find the name.
    captures "not a name in scope nowhere" atUse (const False) [] [sumAtUse] (0, 0, 1),
    captures
      "only the captured record leaves"
      atUse
      inScope
      []
      [sumAtUse, record "sum" other]
      (1, 1, 0),
    -- The offsets tell names of one spelling at one location apart.
    captures
      "two records of one spelling at one location, one captured"
      atUse
      inScope
      []
      [sumAtUse, otherSum]
      (1, 1, 0),
    captures
      "two records of one spelling at one location, both captured"
      [(use, [local "sum" 1, (local "sum" 1) {offsets = offsetsAt 7}])]
      inScope
      []
      [sumAtUse, otherSum]
      (2, 0, 0),
    captures
      "not a local of that spelling at other offsets"
      [(use, [(local "sum" 1) {offsets = offsetsAt 40}])]
      inScope
      []
      [sumAtUse]
      (0, 1, 0),
    -- Without offsets the spelling decides: a capture is never missed.
    captures
      "a local without offsets captures every name of its spelling"
      [(use, [(local "sum" 1) {offsets = Strict.Nothing}])]
      inScope
      []
      [sumAtUse, otherSum]
      (2, 0, 0),
    captures
      "a record without offsets"
      atUse
      inScope
      []
      [sumAtUse {landing = (own "sum" use) {written = withoutOffsets (writtenAt 18)}}]
      (1, 0, 0),
    Test "capture: a local with the offsets of the name comes first" . pure $
      let unplaced =
            Local
              { offsets = Strict.Nothing,
                name = mkInternalName (mkUnique 'z' 2) (mkVarOcc "sum") noSrcSpan
              }
          ls = Map.fromList [(use, [unplaced, local "sum" 1])]
       in case capturesOf ls inScope [] [sumAtUse] of
            Captures {errors = [MacroNameCaptured p]} | p.binder == bindAt -> Passed
            c -> FailedWith (show (length c.errors) ++ " errors"),
    captures
      "a waiting capture waits while its name is not in scope"
      []
      (const False)
      waits
      []
      (0, 0, 1),
    -- An old waiting record and a new match settle in the same call.
    captures
      "a waiting record and a new match, both in scope"
      atUse
      inScope
      waitsAtOther
      [sumAtUse]
      (2, 0, 0),
    captures
      "a waiting record and a new match, both not in scope"
      atUse
      (const False)
      waitsAtOther
      [sumAtUse]
      (0, 0, 2),
    Test "capture: a waiting capture is reported once its name is in scope" . pure $
      case capturesOf Map.empty inScope waits [] of
        Captures {errors = [MacroNameCaptured p], kept = [], unsettled = []}
          | p.binder == bindAt -> Passed
        c -> FailedWith (show (length c.errors) ++ " errors"),
    Test "capture: the error says where the local is bound and quotes the name" . pure $
      case capturesOf (Map.fromList atUse) inScope [] [sumAtUse] of
        Captures {errors = [MacroNameCaptured p], kept = [], unsettled = []}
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
    otherSum = sumAtUse {landing = (own "sum" use) {written = writtenAt 7}}
    waits = [Waiting {record = sumAtUse, binder = (local "sum" 1).name}]
    waitsAtOther =
      [Waiting {record = record "sum" other, binder = (local "sum" 2).name}]
    withoutOffsets w =
      Written
        { clause = w.clause,
          at = removeBufSpan w.at,
          clauseText = w.clauseText
        }
    captures n locals ok ws rs (errors, left, waiting) =
      Test ("capture: " ++ n) . pure $
        let c = capturesOf (Map.fromList locals) ok ws rs
            got = (length c.errors, length c.kept, length c.unsettled)
            counts =
              show (length c.errors)
                ++ " errors, "
                ++ show (length c.kept)
                ++ " kept, "
                ++ show (length c.unsettled)
                ++ " waiting"
         in if got == (errors, left, waiting)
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

-- | A local variable, bound at 'bindAt', with the offsets of the name
-- written at column 18.
local :: String -> Int -> Local
local s u =
  Local
    { offsets = offsetsAt 18,
      name = mkInternalName (mkUnique 'z' (fromIntegral u)) (mkVarOcc s) bindAt
    }

-- | The offsets of a name written at a column of line 6.
offsetsAt :: Int -> Strict.Maybe BufSpan
offsetsAt c = Strict.Just (BufSpan (BufPos c) (BufPos (c + 3)))

-- | A name of clause sumOf, written at line 6, that landed at a place.
own :: String -> RealSrcSpan -> OwnLanding
own s at =
  OwnLanding {name = mkRdrUnqual (mkVarOcc s), written = writtenAt 18, landedIn = at}

-- | Where a name was written in clause sumOf, at a column of line 6.
writtenAt :: Int -> Written
writtenAt c =
  Written
    { clause = ClauseRef "sumOf" 0,
      at = RealSrcSpan (spanAt 6 c (c + 3)) (offsetsAt c),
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
