-- | Unit tests of spreading suspension: the closure, the edges the walk
-- finds in clauses, the uses held, and what a blocked body check gives.
module Spec.Suspend
  ( -- * Tests
    suspendTests,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Hs (GhcPs, HsModule (..))
import GHC.Types.Name.Occurrence (OccName, mkVarOcc, occNameFS, occNameString)
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SrcLoc (GenLocated (..))
import GHC.Utils.Outputable (defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Bodies (Outcome (..), judge)
import Macrame.Internal.Clause (Collection (..), Group (..), collect)
import Macrame.Internal.Scan (Owned (..))
import Macrame.Internal.Signature (BlockReason (..), Blocker (..))
import Macrame.Internal.Signature qualified as Signature
import Macrame.Internal.Suspend (Edge (..), clauseEdges, closure, heldUses)
import Macrame.Internal.Walk (Owner (..), walk)
import Spec.Parse (parseModuleText)
import Spec.Samples (samples)
import Spec.Session (Toolchain)
import Spec.Test (Test (..), Verdict (..))

-- | All the tests of this module.
suspendTests :: Toolchain -> [Test]
suspendTests tc = closureTests ++ judgeTests ++ edgeTests tc ++ heldTests tc

-- Closure

closureTests :: [Test]
closureTests =
  [ spreads "no edges" [] ["a"] ["a"],
    spreads "a chain" [("b", "a"), ("c", "b")] ["a"] ["a", "b", "c"],
    spreads "an edge elsewhere" [("d", "e")] ["a"] ["a"],
    spreads "a cycle" [("b", "c"), ("c", "b"), ("c", "a")] ["a"] ["a", "b", "c"],
    spreads "an edge out of a seed" [("a", "b")] ["a"] ["a"],
    spreads "a self edge" [("a", "a")] ["b"] ["b"]
  ]
  where
    spreads n es seeds want =
      Test ("suspend: closure: " ++ n) . pure $
        let got = closure (occs seeds) [Edge (mkVarOcc f) (mkVarOcc t) | (f, t) <- es]
         in if got == occs want
              then Passed
              else FailedWith ("got " ++ show (map occNameString (Set.toList got)))
    occs = Set.fromList . map mkVarOcc

-- Judging a body check

judgeTests :: [Test]
judgeTests =
  [ Test "suspend: judge: blocked suspends" . pure $
      case judge m (Signature.Blocked (Blocker Nothing (InvolvesSuspended a) :| [])) of
        Suspends _ -> Passed
        _ -> FailedWith "not suspended",
    Test "suspend: judge: unreadable fails, owned by the macro" . pure $
      case samples of
        [] -> FailedWith "no sample diagnostic"
        d : _ -> case judge m (Signature.Unreadable (d :| [])) of
          Failed [Owned {owner = InClausesOf o}] | o == m -> Passed
          _ -> FailedWith "not one diagnostic of the macro"
  ]
  where
    m = mkVarOcc "m"
    a = mkVarOcc "a"

-- Edges and held uses

-- | Parse a module after @macro a x = x@ and give its groups and
-- events.
withModule ::
  Toolchain -> [String] -> ((Collection, HsModule GhcPs) -> Verdict) -> IO Verdict
withModule tc ls k = do
  r <- parseModuleText tc ["TemplateHaskellQuotes"] text
  pure (maybe (FailedWith "does not parse") (\m -> k (collect m.hsmodDecls, m)) r)
  where
    text = unlines ("module Test where" : "macro a x = x" : ls)

-- | A resolver that knows only the groups: an unqualified name spelled
-- like a group's name is that group.
stub :: [Group] -> a -> GenLocated l RdrName -> Maybe OccName
stub groups _ (L _ r) = case r of
  Unqual o -> case [g.name | g <- groups, occNameFS g.name == occNameFS o] of
    n : _ -> Just n
    [] -> Nothing
  _ -> Nothing

edgeTests :: Toolchain -> [Test]
edgeTests tc =
  [ edges "expand" ["macro b = expand a 1"] ["a", "b"] [("b", "a")],
    edges "head binder" ["macro p a = expand a 1"] ["a", "p"] [],
    edges "head binder in a type" ["macro t a = [t| expand a Int |]"] ["a", "t"] [],
    edges
      "binders per clause"
      ["macro q a = expand a 1", "macro q x = expand a x"]
      ["a", "q"]
      [("q", "a")],
    edges "head binder in where" ["macro w a = y where y = expand a 1"] ["a", "w"] [],
    edges
      "expand in where"
      ["macro w2 x = y where y = expand a x"]
      ["a", "w2"]
      [("w2", "a")],
    edges
      "where binder"
      ["macro v = y where { a = 1; y = expand a 1 }"]
      ["a", "v"]
      [],
    edges
      "nested uses"
      ["macro f x = x", "macro n = expand f (expand a 1)"]
      ["a", "f", "n"]
      [("n", "f"), ("n", "a")],
    edges "guard" ["macro gd x | True = expand a x"] ["a"] [("gd", "a")],
    edges "ordinary code" ["z = expand a 1"] ["a"] [],
    edges "name, not checked" ["macro h2 = a"] ["a"] [("h2", "a")],
    edges "name, checked" ["macro h2 = a"] ["a", "h2"] [],
    edges "names of binders" ["macro k a = a", "macro k2 = \\a -> a"] ["a"] [],
    edges "name in a type" ["macro ty = [t| Proxy a |]"] ["a"] [("ty", "a")],
    edges
      "name in an argument"
      ["macro c = expand f a 2", "macro f x = x"]
      ["a", "f"]
      [("c", "f"), ("c", "a")],
    edges
      "loop variable after expand"
      ["macro l ms = each [expand a 1 | a <- ms]"]
      ["a"]
      [],
    edges
      "loop placeholder after expand"
      ["macro l vs = each [expand a 1 | v <- vs, let a = v]"]
      ["a"]
      [],
    edges "loop variable as a name" ["macro l ms = each [a | a <- ms]"] ["a"] [],
    edges
      "lambda binder after expand"
      ["macro k3 = \\a -> expand a 1"]
      ["a", "k3"]
      [("k3", "a")]
  ]
  where
    edges n ls checked want = Test ("suspend: edges: " ++ n) $
      withModule tc ls $ \(c, m) ->
        let gs = c.groups
            got =
              Set.fromList
                [ (occNameString e.from, occNameString e.to)
                | e <- clauseEdges (stub gs) (names checked) gs (walk m)
                ]
         in if got == Set.fromList want then Passed else FailedWith ("got " ++ show got)

heldTests :: Toolchain -> [Test]
heldTests tc =
  [ held "nested use" "z = expand f (expand a 1)" ["a"] ["Test.hs:4:5-25"],
    held "nothing suspended" "z = expand f (expand a 1)" [] [],
    held "own macro" "z = expand a 1" ["a"] ["Test.hs:4:5-14"],
    held "passed by name" "z = expand f a" ["a"] ["Test.hs:4:5-14"],
    held "passed by name, nothing suspended" "z = expand f a" [] []
  ]
  where
    held n l final want = Test ("suspend: held uses: " ++ n) $
      withModule tc ["macro f x = x", l] $ \(c, m) ->
        let got =
              map
                (showSDocOneLine defaultSDocContext . ppr)
                (heldUses (stub c.groups) (names final) (walk m))
         in if got == want then Passed else FailedWith ("got " ++ show got)

names :: [String] -> Set OccName
names = Set.fromList . map mkVarOcc
