-- | Unit tests of the coverage check. Each clause is read with
-- "Spec.Pattern", against made-up sorts and shapes.
module Spec.Coverage
  ( -- * Tests
    coverageTests,
  )
where

import Control.Exception (evaluate)
import Data.Foldable (toList)
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import GHC.Utils.Outputable (SDoc, defaultSDocContext, showSDocOneLine)
import Macrame.Internal.Coverage
  ( Coverage (..),
    MissingLines (..),
    canFail,
    coverage,
    missingLines,
    pprMissing,
    uncovered,
  )
import Macrame.Internal.Diagnostic (Rest (..), Shown (..))
import Macrame.Internal.Pattern (Head (..), Pattern)
import Macrame.Internal.Scope (Entity)
import Macrame.Internal.Signature (Verdict (..))
import Macrame.Internal.Sort (ShapeDecl (..), Sort (..), pprSort)
import Spec.Pattern
  ( conS,
    desc,
    emptyS,
    expr,
    field,
    listOf,
    macroSort,
    meta,
    readHeadText,
    shapeDecls,
    sortVariable,
    strS,
    tree,
    tyS,
    varS,
    wrap,
  )
import Spec.Session (Toolchain)
import Spec.Test (Test (..))
import Spec.Test qualified as Spec
import System.Timeout (timeout)

-- | Every shape the tests know.
shapes :: Map Entity ShapeDecl
shapes = Map.fromList [(d.name, d) | d <- shapeDecls]

-- | The coverage tests.
coverageTests :: Toolchain -> [Test]
coverageTests tc =
  [ judged [listOf expr] ["[]", "(g : gs)"] [],
    judged [listOf expr] ["[]", "[x]"] ["(_ : _ : _)"],
    judged [listOf expr] ["(x : xs)"] ["[]"],
    judged [listOf expr] ["[x, y]"] ["[]", "[_]", "(_ : _ : _ : _)"],
    judged [listOf expr] ["[]", "[_]", "(_ : _ : _)"] [],
    judged [listOf expr] ["[]", "[1]", "(_ : _ : _)"] ["[_]"],
    judged [listOf expr] ["[]", "((x :@ A) : xs)"] ["(_ : _)"],
    judged [listOf expr] ["xs@[]", "(x : xs)"] [],
    judged [listOf expr] ["[]", "(x : rest@[])", "(x : y : ys)"] [],
    judged [expr] ["[]", "(x : xs)"] ["_"],
    judged [expr] ["[]", "(x : xs)", "e"] [],
    judged [expr] ["x@1"] ["_"],
    judged [strS] ["\"a\""] ["_"],
    judged [tyS] ["(Maybe t)", "Int"] ["_"],
    judged [field] ["(f :@ Optional :: _)"] ["_"],
    judged [field] ["(f :@ Optional :: _)", "(f :: _)"] [],
    judged [expr, expr] ["x x"] ["_ _"],
    judged [expr, expr] ["x x", "x y"] [],
    judged [field, field] ["(a :: t) (b :: t)"] ["_ _"],
    judged [conS, conS] ["T T"] ["_ _"],
    judged [tree] ["(Leaf v)"] ["(Node _)"],
    judged [tree] ["(Leaf v)", "(Node [])"] ["(Node (_ : _))"],
    judged [tree] ["(Leaf v)", "(Node [])", "(Node (t : ts))"] [],
    judged [tree] ["(Leaf v)", "(Node [Leaf w, t])", "(Node ts)"] [],
    judged [tree] ["(Leaf v)", "(Node ts@[])", "(Node (_ : _))"] [],
    judged
      [tree]
      ["(Leaf v)", "(Node [Node us])"]
      ["(Node [])", "(Node (Leaf _ : _))", "(Node (Node _ : _ : _))"],
    judged [listOf tree] ["[]", "[Leaf v]"] ["(Leaf _ : _ : _)", "(Node _ : _)"],
    judged [desc] ["(Record c fs)"] ["(Sum _ _)"],
    judged [Tuple (listOf expr) expr []] ["([], x)"] ["(_ : _, _)"],
    judged [Unit] ["()"] [],
    judged [Annotated (listOf expr) tyS] ["([] :: t)"] ["(_ : _ :: _)"],
    judged
      [listOf expr, listOf expr]
      ["[] []", "(x : xs) (y : ys)"]
      ["[] (_ : _)", "(_ : _) []"],
    judged [listOf (listOf expr)] ["[]", "([] : _)"] ["((_ : _) : _)"],
    judged [listOf emptyS] ["[]"] [],
    judged [emptyS] ["x"] [],
    judged [conS] ["x"] [],
    judged [varS] ["x"] [],
    judged [macroSort] ["x"] [],
    judged [sortVariable] ["x"] [],
    finite,
    judgedWith Map.empty [tree] ["(Leaf v)", "(Node ts)"] ["_"],
    judgedWith Map.empty [tree] ["x"] [],
    shownLines
      "more than 4"
      [meta]
      ["Optional"]
      ["(Key _)", "(Default _)", "(Nest _)", "Opt"]
      MoreNotShown,
    shownLines
      "exactly 4"
      [meta]
      ["Optional", "(Key k)", "(Default d)", "(Nest n)", "Opt"]
      ["A", "B", "C", "T"]
      AllShown,
    shownLines "one" [desc] ["(Record c fs)"] ["(Sum _ _)"] AllShown,
    fails expr "x" False,
    fails (Tuple expr expr []) "(a, b)" False,
    fails expr "(a, b)" True,
    fails wrap "(Wrap e)" False,
    fails field "(f :: _)" False,
    fails expr "(f :: _)" True,
    fails Unit "()" False,
    fails expr "()" True,
    fails (listOf emptyS) "[]" False,
    fails (listOf expr) "[x]" True,
    fails tree "(Leaf v)" True,
    fails expr "1" True,
    fails expr "(x :@ A)" True
  ]
  where
    judged = judgedWith shapes

    -- The missing lists of a macro with these clauses; none if complete.
    judgedWith m sorts clauses want =
      coverageTest (describe sorts clauses) $ do
        r <- readHeads tc sorts clauses
        pure $ case r of
          Left e -> Spec.FailedWith e
          Right hs ->
            let got = case coverage m sorts hs of
                  Complete -> []
                  Incomplete ms -> map (render . pprMissing) (toList ms)
             in expect (got == want) ("got " ++ show got)

    -- The search ends on a nested list.
    finite =
      coverageTest "[[x]] at [[Expr]] ends" $ do
        r <- readHeads tc [listOf (listOf expr)] ["[[x]]"]
        case r of
          Left e -> pure (Spec.FailedWith e)
          Right hs -> do
            let rows = map (.patterns) (toList hs)
                ms = uncovered shapes [listOf (listOf expr)] rows
            n <- timeout 5000000 (evaluate (length ms))
            pure $ case n of
              Nothing -> Spec.FailedWith "does not end"
              Just k -> expect (k > 0) "no missing list"

    -- What a warning shows.
    shownLines n sorts clauses want more =
      coverageTest ("lines: " ++ n) $ do
        r <- readHeads tc sorts clauses
        pure $ case r of
          Left e -> Spec.FailedWith e
          Right hs -> case coverage shapes sorts hs of
            Complete -> Spec.FailedWith "complete"
            Incomplete ms ->
              let ls = missingLines ms
                  got = [render s | Shown s <- toList ls.shown]
               in expect (got == want && ls.rest == more) ("got " ++ show (got, ls.rest))

    -- Whether one pattern can fail.
    fails s text want =
      coverageTest ("can fail: " ++ text ++ " at " ++ render (pprSort s)) $ do
        r <- readHeads tc [s] [text]
        pure $ case r of
          Right (h :| []) | [p] <- h.patterns -> check p
          Right _ -> Spec.FailedWith "not one pattern"
          Left e -> Spec.FailedWith e
      where
        check :: Pattern -> Spec.Verdict
        check p =
          let got = canFail shapes p
           in expect (got == want) ("got " ++ show got)

-- | Read each clause against the sorts.
readHeads :: Toolchain -> [Sort] -> [String] -> IO (Either String (NonEmpty Head))
readHeads tc sorts clauses = do
  rs <- traverse one clauses
  pure $
    sequence rs >>= \hs -> case hs of
      h : hs' -> Right (h :| hs')
      [] -> Left "no clause"
  where
    one c = do
      r <- readHeadText tc [] sorts c
      pure $
        r >>= \v -> case v of
          Readable h -> Right h
          Unreadable _ -> Left ("does not read: " ++ c)
          Blocked _ -> Left ("blocked: " ++ c)

-- | A coverage test, named.
coverageTest :: String -> IO Spec.Verdict -> Test
coverageTest n = Test ("coverage: " ++ n)

-- | The sorts and clauses, as a test name.
describe :: [Sort] -> [String] -> String
describe sorts clauses =
  unwords (map (render . pprSort) sorts) ++ " | " ++ intercalate ", " clauses

-- | Passes if the check holds, else fails with the reason.
expect :: Bool -> String -> Spec.Verdict
expect ok why = if ok then Spec.Passed else Spec.FailedWith why

-- | A document on one line.
render :: SDoc -> String
render = showSDocOneLine defaultSDocContext
