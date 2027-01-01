-- | Unit tests of hygiene: scoping and renaming of the local binders of
-- a body. Each test parses a body with GHC's parser, reads it, and
-- renames it or looks at its scoping.
module Spec.Hygiene
  ( -- * Tests
    hygieneTests,
  )
where

import Control.Exception (SomeException, evaluate, try)
import Data.List (elemIndex, sort, sortBy)
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import GHC.Hs (HsModule (..))
import GHC.Parser.Annotation (getLocA)
import GHC.Types.Name.Occurrence (mkVarOcc, occNameString)
import GHC.Types.Name.Reader (RdrName, mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc (leftmost_smallest, unLoc)
import GHC.Utils.Outputable (defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    FreshNameScope (..),
    LocalBinder (..),
    ScopeProblem (..),
    UnusedMacroLocal (..),
  )
import Macrame.Internal.Hygiene
  ( Binder (..),
    FreshCount (..),
    ListRead (..),
    NewName (..),
    Occurrence (..),
    PatternSpread (..),
    Renaming (..),
    Role (..),
    Scoping (..),
    TypeArguments (..),
    Visibility (..),
    emptyEnv,
    freshName,
    isFreshName,
    locallyBound,
    renameLocals,
    scopeSyntax,
    scopingOf,
    spreadClashes,
    strayReads,
    unusedLocals,
  )
import Macrame.Internal.Sort (Result (..), freshListSort)
import Macrame.Internal.Term (Term, pprTerm)
import Spec.Check
  ( Kind (..),
    Source (..),
    Vars,
    checkedText,
    checkedTextIn,
    ds,
    ex,
    readTextIn,
  )
import Spec.Parse (parseModuleText)
import Spec.Pattern (conS, expr, listOf)
import Spec.Session (Toolchain)
import Spec.Test (Test (..), Verdict (..))

-- | All hygiene tests.
hygieneTests :: Toolchain -> [Test]
hygieneTests tc =
  nameTests
    ++ renameTests tc
    ++ opaqueTests tc
    ++ scopingTests tc
    ++ loopTests tc
    ++ patternSpreadTests tc
    ++ listReadTests tc

-- Helpers

-- | The extensions the bodies may need.
extensions :: [String]
extensions =
  [ "NamedFieldPuns",
    "RecordWildCards",
    "Arrows",
    "QuasiQuotes",
    "RecursiveDo",
    "ParallelListComp",
    "TransformListComp",
    "MultiWayIf",
    "ViewPatterns",
    "PatternSynonyms"
  ]

-- | The flags the bodies are scoped with: the test modules turn
-- RequiredTypeArguments on.
flags :: TypeArguments
flags = RequiredTypeArguments

-- | A body renamed, from a count.
rename :: Int -> Term -> Renaming
rename n = renameLocals flags (FreshCount n)

-- | The scoping of a body.
scope :: Term -> Scoping
scope = scopingOf flags

-- | A body, read.
readBody :: Toolchain -> Vars -> Source -> IO (Either String Term)
readBody tc vs s = fmap snd <$> readTextIn tc extensions vs [] s

-- | A term, on one line.
printed :: Term -> String
printed t = showSDocOneLine defaultSDocContext (pprTerm t)

-- | A test on a body that reads.
onBody :: Toolchain -> String -> Vars -> Source -> (Term -> Maybe String) -> Test
onBody tc n vs s judge = Test ("hygiene: " ++ n) $ do
  r <- readBody tc vs s
  pure $ case r of
    Left e -> FailedWith e
    Right t -> maybe Passed FailedWith (judge t)

-- | The body renamed from 1 prints like this.
renames :: Toolchain -> String -> Vars -> Source -> String -> Test
renames tc n vs s want = onBody tc n vs s $ \t ->
  let got = printed (rename 1 t).term
   in if got == want then Nothing else Just ("got " ++ show got)

-- | The binders of a body: spelling, renamed or kept, number of uses.
bindersOf :: Term -> [String]
bindersOf t = map one (scope t).binders
  where
    one b = spelling b.written ++ newName b.newName ++ " " ++ show b.uses
    newName f = case f of
      Renamed r -> " as " ++ name r
      Kept -> " kept"
    spelling n = name (unLoc n)

-- | The binders of a body are these.
binds :: Toolchain -> String -> Vars -> Source -> [String] -> Test
binds tc n vs s want = onBody tc n vs s $ \t ->
  let got = bindersOf t
   in if got == want then Nothing else Just ("got " ++ show got)

-- | A name's spelling.
name :: RdrName -> String
name = occNameString . rdrNameOcc

-- | A variable name.
var :: String -> RdrName
var = mkRdrUnqual . mkVarOcc

-- | A test of something true.
check :: String -> Bool -> Test
check n b = Test ("hygiene: " ++ n) (pure (if b then Passed else FailedWith "false"))

-- | A head variable @xs@ of sort @[Expr]@.
exprs :: Vars
exprs = [("xs", listOf expr)]

-- | A head variable @cs@ of sort @[Con]@.
cons :: Vars
cons = [("cs", listOf conS)]

-- Tests

-- | Fresh names.
nameTests :: [Test]
nameTests =
  [ check "fresh name" (shown (freshName (FreshCount 3) (var "y")) == "_y%3"),
    check "fresh operator" (shown (freshName (FreshCount 3) (var "+++")) == "_+++%3"),
    check "isFreshName accepts _y%12" (isFreshName (freshName (FreshCount 12) (var "y"))),
    check "isFreshName rejects y, _y, _y%, y%1, _%1" $
      not (any (isFreshName . var) ["y", "_y", "_y%", "y%1", "_%1"])
  ]
  where
    shown = showSDocOneLine defaultSDocContext . ppr

-- | Renaming, form by form.
renameTests :: Toolchain -> [Test]
renameTests tc =
  [ renames tc "lambda" [] (ex "\\x -> x") "{e: \\ _x%1 -> _x%1}",
    renames
      tc
      "inner shadows outer"
      []
      (ex "\\x -> \\x -> x")
      "{e: \\ _x%1 -> \\ _x%2 -> _x%2}",
    renames
      tc
      "a let group is recursive"
      []
      (ex "let f = g; g = f in f")
      "{e: let _f%1 = _g%2 _g%2 = _f%1 in _f%1}",
    renames
      tc
      "a signature names the binder"
      []
      (ex "let f :: Int; f = 1 in f")
      "{e: let _f%1 :: Int _f%1 = 1 in _f%1}",
    renames
      tc
      "patterns bind left to right"
      []
      (ex "\\(f, f -> 4) -> f")
      "{e: \\ (_f%1, _f%1 -> 4) -> _f%1}",
    renames
      tc
      "the right side of a do binding sees the scope before"
      []
      (ex "\\x -> do { x <- x; pure x }")
      "{e: \\ _x%1 -> do _x%2 <- _x%1 pure _x%2}",
    renames
      tc
      "mdo binders scope over the block"
      []
      (ex "mdo { a <- pure b; b <- pure a; pure b }")
      "{e: mdo _a%1 <- pure _b%2 _b%2 <- pure _a%1 pure _b%2}",
    renames
      tc
      "guards bind for the guards after them"
      []
      (ex "\\x -> case x of { y | Just z <- y, let w = z -> w }")
      "{e: \\ _x%1 -> case _x%1 of _y%2 | Just _z%3 <- _y%2, let _w%4 = _z%3 -> _w%4}",
    renames
      tc
      "a multi-way if binds per alternative"
      []
      (ex "\\n -> if | let m = n, m > 0 -> m | otherwise -> 0")
      "{e: \\ _n%1 -> if | let _m%2 = _n%1, _m%2 > 0 -> _m%2 | otherwise -> 0}",
    renames
      tc
      "parallel blocks don't see each other"
      exprs
      (ex "[ (x, y) | x <- xs | y <- x ]")
      "{e: [(_x%1,  _y%2) | _x%1 <- Hole%0 |  _y%2 <- x] | Hole%0 = <xs>}",
    renames
      tc
      "then sees the scope before the statements"
      exprs
      (ex "\\g -> [ (x, g) | x <- xs, g <- [1], then g ]")
      ( "{e: \\ _g%1 -> [(_x%2,  _g%3) | _x%2 <- Hole%0, _g%3 <- [1], then _g%1]"
          ++ " | Hole%0 = <xs>}"
      ),
    renames
      tc
      "a pun in a construction"
      []
      (ex "\\name -> T { name }")
      "{e: \\ _name%1 -> T {name = _name%1}}",
    renames
      tc
      "a pun in a pattern"
      []
      (ex "\\T { name } -> name")
      "{e: \\ T {name = _name%1} -> _name%1}",
    renames
      tc
      "a pun in an update"
      []
      (ex "\\name r -> r { name }")
      "{e: \\ _name%1 _r%2 -> _r%2 {name = _name%1}}",
    renames
      tc
      "a qualified pun binds the name"
      []
      (ex "\\M.T { M.name } -> name")
      "{e: \\ M.T {M.name = _name%1} -> _name%1}",
    renames
      tc
      "a field label is not a binder"
      []
      (ex "\\name -> T { name = name }")
      "{e: \\ _name%1 -> T {name = _name%1}}",
    renames
      tc
      "head variables are not binders"
      [("v", expr)]
      (ex "\\x -> v + x")
      "{e: \\ _x%1 -> Hole%0 + _x%1 | Hole%0 = <v>}",
    renames
      tc
      "a name passed to a macro is renamed, not the macro"
      []
      (ex "\\f -> expand f f")
      "{e: \\ _f%1 -> Hole%0 | Hole%0 = expand f _f%1}",
    renames
      tc
      "type variables are not renamed"
      []
      (ex "\\x -> (x :: a)")
      "{e: \\ _x%1 -> (_x%1 :: a)}",
    renames tc "a name quote is a use" [] (ex "\\x -> 'x") "{e: \\ _x%1 -> '_x%1}",
    renames
      tc
      "only the hole changed"
      []
      (ex "\\_ -> expand f (\\z -> z)")
      "{e: \\ _ -> Hole%0 | Hole%0 = expand f {e: \\ _z%1 -> _z%1}}",
    renames
      tc
      "a declaration body's definitions keep their names"
      []
      (ds "f x = x; g = f")
      "{d: f _x%1 = _x%1; g = f}",
    Test "hygiene: the count goes on" $ do
      r <- readBody tc [] (ex "\\x -> x")
      pure $ case r of
        Left e -> FailedWith e
        Right t ->
          let x = rename 5 t
              FreshCount n = x.next
           in if printed x.term == "{e: \\ _x%5 -> _x%5}" && n == 6
                then Passed
                else FailedWith (printed x.term ++ " " ++ show n)
  ]

-- | Binders that keep their names.
opaqueTests :: Toolchain -> [Test]
opaqueTests tc =
  [ binds
      tc
      "a wildcard pattern keeps outer binders"
      []
      (ex "\\x -> \\T {..} -> x")
      ["x kept 1"],
    binds
      tc
      "a wildcard construction keeps the binders in scope"
      []
      (ex "let a = 1 in T { b = \\z -> z, .. }")
      ["a kept 0", "z as _z%1 1"],
    binds
      tc
      "an opaque form in a hole counts"
      []
      (ex "\\x -> expand f (\\T {..} -> 1)")
      ["x kept 0"],
    binds tc "proc" [] (ex "\\f -> proc y -> f -< y") ["f kept 0"],
    binds
      tc
      "a hole under proc is walked"
      []
      (ex "proc y -> expand f (\\z -> z) -< y")
      ["z as _z%1 1"],
    binds tc "a splice" [] (ex "\\x -> $(foo)") ["x kept 0"],
    binds tc "a quasi-quote" [] (ex "\\x -> [q|x|]") ["x kept 0"],
    binds tc "a type use" [] (ex "\\a -> (undefined :: a)") ["a kept 0"],
    onBody tc "a type variable, without RequiredTypeArguments" [] tyVar $ \t ->
      let got = printed (renameLocals NoRequiredTypeArguments (FreshCount 1) t).term
          want = "{e: \\ _a%1 -> let _f%2 :: a -> a _f%2 = id in _f%2 _a%1}"
       in if got == want then Nothing else Just ("got " ++ show got),
    onBody tc "after a wildcard pattern, names may be bound" [] wild $ \t ->
      let s = scope t
       in case ([o.visibility | o <- s.occurrences], length s.opaqueForms) of
            ([PossiblyBound], 1) -> Nothing
            other -> Just (show other)
  ]
  where
    wild = ex "\\T {..} -> y"
    tyVar = ex "\\a -> let f :: a -> a; f = id in f a"

-- | What the scoping records.
scopingTests :: Toolchain -> [Test]
scopingTests tc =
  [ binds tc "uses are counted" [] (ex "\\x -> x + x") ["x as _x%1 2"],
    binds
      tc
      "a signature is not a use"
      []
      (ex "let f :: Int; f = 1 in 2")
      ["f as _f%1 0"],
    binds
      tc
      "one binder per spelling in a group"
      []
      (ex "let f 1 = 1; f _ = 2 in f")
      ["f as _f%1 1"],
    onBody tc "roles" [] (ex "\\name -> (T { name }, \\T { name } -> 1)") $ \t ->
      let got = [o.role | o <- (scope t).occurrences]
       in if got == [BindingSite, PunUse, PunBindingSite]
            then Nothing
            else Just (show got),
    onBody tc "unused binders" [] unused $ \t ->
      let got = [(name p.name, kind p.binder) | UnusedMacroLocal p <- unusedIn t]
          kind k = case k of
            PatternBinder -> "pattern"
            LetBinder -> "let"
       in if got == [("y", "let")] then Nothing else Just (show got),
    onBody tc "unused binders, renamed" [] (ex "\\x -> let y = 1 in 2") $ \t ->
      let got = sort [name p.name | UnusedMacroLocal p <- unusedIn t]
       in if got == ["x", "y"] then Nothing else Just (show got),
    onBody tc "locally bound names" [] (ex "\\o -> expand f o + p") $ \t ->
      let n = Set.size (locallyBound (scope t))
       in if n == 2 then Nothing else Just (show n),
    onBody tc "a pattern synonym is scoped apart" [] synonym $ \t ->
      let sc = scope t
          locals s = [name (unLoc o.written) | o <- s.occurrences, isJust o.binder]
          got = (locals sc, map locals sc.patternSynonyms)
       in if got == (["z", "z"], [["x", "x", "y", "y", "z", "z", "x"]])
            then Nothing
            else Just (show got),
    renames
      tc
      "a pattern synonym keeps its names, but for the binders in its holes"
      []
      (ds "pattern P x <- C x where P x = C (expand f (\\z -> z x))")
      ( "{d: pattern P x <- C x where P x = C Hole%0"
          ++ " | Hole%0 = expand f {e: \\ _z%1 -> _z%1 x}}"
      )
  ]
  where
    synonym = ds "pattern P x <- C x where P x = C ((\\y -> y) (expand f (\\z -> z x)))"
    unused = ex "\\x -> (let y = 1 in 2, \\_z -> \\T {..} -> x)"
    unusedIn = unusedLocals flags (var "m")

-- | Raw and checked loops.
loopTests :: Toolchain -> [Test]
loopTests tc =
  [ binds
      tc
      "a generator variable hides an outer binder"
      exprs
      (ex "\\o -> each [ o | o <- xs ]")
      ["o as _o%1 0"],
    binds
      tc
      "an outer binder seen in a raw loop"
      cons
      (ex "\\f -> each [ f | C <- cs ]")
      ["f as _f%1 1"],
    binds
      tc
      "a raw equation loop's function is a group binder"
      cons
      (ex "let each f C | C <- cs = True in f")
      ["f as _f%1 1"],
    Test "hygiene: renaming a raw loop panics" $ do
      r <- readBody tc cons (ex "each [ 1 | C <- cs ]")
      case r of
        Left e -> pure (FailedWith e)
        Right t -> do
          x <- try @SomeException (evaluate (count (rename 1 t)))
          pure (either (const Passed) (const (FailedWith "no panic")) x),
    checkedRenames
      "a checked equation loop in a let is one binder with the equation"
      cons
      (Returns expr)
      (ex "let each f C | C <- cs = True; f _ = False in f")
      ( "{e: let Hole%0 = Hole%0 _f%1 _ = False in _f%1 | Hole%0 = "
          ++ "each {{d: _f%1 Hole%0 = True | Hole%0 = <C>} | C <- <cs>}}"
      ),
    checkedRenames
      "an equation loop at the top keeps its function"
      cons
      ReturnsDecls
      (ds "each f C | C <- cs = 1")
      "{d: Hole%0 | Hole%0 = each {{d: f Hole%0 = 1 | Hole%0 = <C>} | C <- <cs>}}",
    Test "hygiene: read and checked bodies agree on local names" $ do
      let s = ex "\\o -> each [ (o, C) | C <- cs ]"
      r <- readBody tc cons s
      c <- checkedText tc cons s (Returns expr)
      pure $ case (r, c) of
        (Right t, Right u)
          | locallyBound (scope t) == locallyBound (scope u) -> Passed
          | otherwise -> FailedWith "they differ"
        (Left e, _) -> FailedWith e
        (_, Left e) -> FailedWith e
  ]
  where
    count x = case x.next of FreshCount n -> n
    checkedRenames n vs res s want = Test ("hygiene: " ++ n) $ do
      r <- checkedText tc vs s res
      pure $ case r of
        Left e -> FailedWith e
        Right t ->
          let got = printed (rename 1 t).term
           in if got == want then Passed else FailedWith ("got " ++ show got)

-- | A @Spread@ in a pattern: no binder, and one per fresh list.
patternSpreadTests :: Toolchain -> [Test]
patternSpreadTests tc =
  [ binds tc "the operand is no binder" fresh (ex "\\(P (Spread xs)) -> 1") [],
    renames
      tc
      "the binders next to a spread are renamed"
      fresh
      (ex "\\(C a (Spread xs)) -> a")
      "{e: \\ (C _a%1 Hole%0) -> _a%1 | Hole%0 = <xs>}",
    binds
      tc
      "in a raw loop, the operand is no binder"
      exprs
      (ex "each [ \\(P (Spread ys)) -> n | n <- xs ]")
      [],
    -- The binder and the operand.
    onBody tc "in a raw loop, the operand can be a local binder" exprs outer $ \t ->
      let n = Set.size (locallyBound (scope t))
       in if n == 2 then Nothing else Just (show n),
    Test "hygiene: in module code, Spread is a constructor" $ do
      m <- parseModuleText tc [] "module M where\nf = \\(P (Spread ys)) -> ys\n"
      let found = [name (unLoc b.written) | b <- maybe [] inModule m]
      pure (if found == ["ys"] then Passed else FailedWith ("got " ++ show found)),
    onBody tc "each spread is recorded" fresh two $ \t ->
      let n = length (scope t).patternSpreads
       in if n == 2 then Nothing else Just (show n),
    clashes "one spread" (reads' (ex "\\(P (Spread xs)) -> 1")) [],
    clashes "two spreads" (reads' two) [(0, 1)],
    clashes
      "three spreads"
      (reads' (ex "\\(C (Spread xs) (Spread xs) (Spread xs)) -> 1"))
      [(0, 1), (0, 2)],
    clashes
      "a where is walked before the right side"
      (reads' (ds "f = \\(P (Spread xs)) -> 1 where P (Spread xs) = f"))
      [(0, 1)],
    clashes
      "a generator's list is walked before the element"
      (checks (ex inList))
      [(0, 1)],
    clashes
      "two loops, each with its list"
      (checks (ex ("\\_ -> (" ++ perList ++ ", " ++ perList ++ ")")))
      [],
    clashes
      "two spreads of the list of one loop"
      (checks (ex ("\\_ -> " ++ perListTwice)))
      [(0, 1)]
  ]
  where
    fresh = [("xs", freshListSort), ("ess", listOf (listOf expr))]
    outer = ex "\\ys -> each [ \\(P (Spread ys)) -> n | n <- xs ]"
    two = ex "\\(P (Spread xs)) (P (Spread xs)) -> 1"
    inList = "\\_ -> each [ \\(P (Spread xs)) -> x | x <- [\\(P (Spread xs)) -> 1] ]"
    perList = "each [ \\(P (Spread zs)) -> 1 " ++ zsPerList
    perListTwice = "each [ \\(P (Spread zs)) (P (Spread zs)) -> 1 " ++ zsPerList
    zsPerList = "| es <- ess, let zs = freshLocals es ]"
    inModule HsModule {hsmodDecls = decls} = (scopeSyntax flags emptyEnv decls).binders
    reads' = readBody tc fresh
    checks s = checkedText tc fresh s (Returns expr)
    -- The first spread and the one reported, by their place in the
    -- source, from 0.
    clashes n get want = Test ("hygiene: spreads: " ++ n) $ do
      r <- get
      pure $ case r of
        Left e -> FailedWith e
        Right t ->
          let places =
                sortBy leftmost_smallest [getLocA s.list | s <- (scope t).patternSpreads]
              place at = elemIndex at places
              got =
                [ (i, j)
                | FreshNameScope p <- spreadClashes (scope t),
                  SpreadTwice first <- [p.problem],
                  Just i <- [place first],
                  Just j <- [place p.at]
                ]
           in if got == want then Passed else FailedWith ("got " ++ show got)

-- | An error of a read, and the read and the @Spread@ it is about, by
-- their order in the source, from 0.
data Stray
  = Unbound Int
  | Outside Int Int
  | OwnQualifier Int Int
  | Hidden Int
  | -- | At a loop variable, not at a read.
    HiddenVariable
  | -- | Another problem, or a place that is not a read or a Spread.
    OtherProblem
  deriving (Eq, Show)

-- | Reads of a fresh list. @R@ in a body stands for a generator over
-- @xs@.
listReadTests :: Toolchain -> [Test]
listReadTests tc =
  [ stray "a lambda" (ex "\\(P (Spread xs)) -> R") [],
    stray "an alternative" (ex "case 1 of P (Spread xs) -> R") [],
    stray "a local equation" (ex "let g (P (Spread xs)) = R in g") [],
    stray "a let pattern" (ex "let P (Spread xs) = g in R") [],
    stray "another binding of a let" (ex "let { r = R; P (Spread xs) = g } in r") [],
    stray "a where" (ds "f = R where P (Spread xs) = g") [],
    stray "a do bind" (ex "do { P (Spread xs) <- g; R }") [],
    stray "a do let" (ex "do { let { P (Spread xs) = g }; R }") [],
    stray "a rec" (ex "do { rec { r <- R; P (Spread xs) <- g }; R }") [],
    stray "an mdo" (ex "mdo { r <- R; P (Spread xs) <- g; R }") [],
    stray
      "a later rec"
      (ex "do { P (Spread xs) <- g; rec { (h R -> y) <- k }; y }")
      [],
    stray
      "a later mdo"
      (ex "do { P (Spread xs) <- g; mdo { (h R -> y) <- k; y } }")
      [],
    stray "a comprehension" (ex "[R | P (Spread xs) <- g]") [],
    stray "a parallel comprehension" (ex "[R | P (Spread xs) <- g | y <- h]") [],
    stray "the last block" (ex "[R | y <- h | P (Spread xs) <- g]") [],
    stray "a pattern guard" (ds "f y | P (Spread xs) <- y = R") [],
    stray "a view pattern to the right" (ex "\\(P (Spread xs), (g R -> y)) -> y") [],
    stray "a later argument" (ds "f (P (Spread xs)) (g R -> y) = y") [],
    stray "to the right in a let" (ex "let (P (Spread xs), (g R -> y)) = h in y") [],
    stray "a list from outside" (ds "f (P (Spread xs)) = y where (g R -> y) = h") [],
    stray
      "parts of terms"
      (ex "\\(P (Spread xs)) -> (R, [R], expand swap (R, 1))")
      [],
    stray
      "a let of the same loop"
      (ex ("each [\\(P (Spread zs)) -> " ++ readZs ++ " | " ++ makeZs ++ "]"))
      [],
    -- View patterns of a group.
    stray
      "a view in a let"
      (ex "let { P (Spread xs) = g; (h R -> y) = k } in y")
      [Outside 0 0],
    stray
      "a view in a where"
      (ds "f = y where { P (Spread xs) = g; (h R -> y) = k }")
      [Outside 0 0],
    stray
      "a view in a rec"
      (ex "do { rec { P (Spread xs) <- g; (h R -> y) <- k }; y }")
      [Outside 0 0],
    stray
      "a view in an mdo"
      (ex "mdo { P (Spread xs) <- g; (h R -> y) <- k; y }")
      [Outside 0 0],
    stray
      "to the left in a let"
      (ex "let ((h R -> y), P (Spread xs)) = g in y")
      [Outside 0 0],
    stray
      "a lambda in a view"
      (ex "let { P (Spread xs) = g; ((\\z -> R) -> y) = k } in y")
      [Outside 0 0],
    -- No Spread.
    stray "no spread" (ex "f R") [Unbound 0],
    stray "no spread, three reads" (ex "\\y -> (R, y, [R], R)") [Unbound 0],
    stray
      "two loops, a spread in the first"
      ( ex $
          "\\_ -> (each [\\(P (Spread zs)) -> "
            ++ readZs
            ++ " | "
            ++ makeZs
            ++ "], each ["
            ++ readZs
            ++ " | "
            ++ makeZs
            ++ "])"
      )
      [Unbound 1],
    -- Outside the scope.
    stray "outside the lambda" (ex "\\_ -> (\\(P (Spread xs)) -> 1, R)") [Outside 0 0],
    stray "another branch" (ex "case 1 of { P (Spread xs) -> 1; _ -> R }") [Outside 0 0],
    stray "an earlier statement" (ex "do { R; P (Spread xs) <- g; 1 }") [Outside 0 0],
    stray
      "a view pattern to the left"
      (ex "\\(g R -> y) (P (Spread xs)) -> y")
      [Outside 0 0],
    -- In a qualifier of the loop.
    stray
      "a qualifier of an equation"
      (ds "each f (P (Spread xs)) | x <- xs = x")
      [OwnQualifier 0 0],
    stray
      "a qualifier of an alternative"
      (ex "case 1 of Each P (Spread xs) | x <- xs -> x")
      [OwnQualifier 0 0],
    stray "a nested list" (ds "each f (P (Spread xs)) | y <- R = y") [OwnQualifier 0 0],
    -- A spread.
    stray "a spread in code" (ex "\\(P (Spread xs)) -> g (spread xs)") [],
    stray "a spread in a term" (ex "\\(P (Spread xs)) -> expand allOf [spread xs]") [],
    stray "a spread, no Spread" (ex "g (spread xs)") [Unbound 0],
    stray "a spread and a generator, no Spread" (ex "(g (spread xs), R)") [Unbound 0],
    stray
      "a spread outside, in code"
      (ex "\\_ -> (\\(P (Spread xs)) -> 1, \\z -> z (spread xs))")
      [Outside 0 0],
    stray
      "a spread outside, in terms"
      (ex "(\\(P (Spread xs)) -> 1, [spread xs], (1, spread xs), g (spread xs))")
      [Outside 0 0, Outside 1 0, Outside 2 0],
    stray
      "a spread in the list of a spread"
      (ex "(\\(P (Spread xs)) -> 1, g (spread [1, spread xs]))")
      [Outside 0 0],
    stray
      "a spread in the list of a generator"
      (ds "each f (P (Spread xs)) | y <- [spread xs] = y")
      [OwnQualifier 0 0],
    stray
      "a spread in a view in a let"
      (ex "let { P (Spread xs) = g; (h (spread xs) -> y) = k } in y")
      [Outside 0 0],
    stray
      "a spread in proc"
      (ex "\\(P (Spread xs)) -> proc y -> g (spread xs) -< y")
      [Hidden 0],
    stray
      "a spread in a type"
      (ex "(\\(P (Spread xs)) -> 1, 1 :: expand tyOfAll [spread xs])")
      [Outside 0 0],
    -- In a skipped form.
    stray
      "a generator and its variable in proc"
      (ex "\\(P (Spread xs)) -> proc y -> g R -< y")
      [Hidden 0],
    stray
      "a variable in proc"
      (ex "\\(P (Spread xs)) -> each [proc y -> g x -< y | x <- xs]")
      [HiddenVariable],
    stray "a raw loop" (ex "\\_ -> (R, each [y | y <- expand skipped 1])") [],
    Test "hygiene: reads: after the second spreads" $ do
      r <- body (ex "\\_ -> (R, \\(P (Spread xs)) (P (Spread xs)) -> 1)")
      pure $ case r of
        Left e -> FailedWith e
        Right b ->
          let sc = scope b
           in case [p.problem | FreshNameScope p <- spreadClashes sc ++ strayReads sc] of
                [SpreadTwice _, ReadOutsideScope _] -> Passed
                ps -> FailedWith (show (length ps) ++ " errors, or the wrong ones")
  ]
  where
    makeZs = "es <- ess, let zs = freshLocals es"
    readZs = "each [z | z <- zs]"
    vars = [("xs", freshListSort), ("ess", listOf (listOf expr))]
    body (Source k t) =
      checkedTextIn tc extensions vars (Source k (concatMap written t)) $ case k of
        DeclsText -> ReturnsDecls
        _ -> Returns expr
    written c = if c == 'R' then "(each [x | x <- xs])" else [c]
    stray n src want = Test ("hygiene: reads: " ++ n) $ do
      r <- body src
      pure $ case r of
        Left e -> FailedWith e
        Right b ->
          let sc = scope b
              spreads = sortBy leftmost_smallest [getLocA s.list | s <- sc.patternSpreads]
              places = sortBy leftmost_smallest [getLocA x.list | x <- sc.listReads]
              readAt p = elemIndex p.at places
              spreadAt s = elemIndex s spreads
              one p = fromMaybe OtherProblem $ case p.problem of
                NoSpread -> Unbound <$> readAt p
                ReadOutsideScope s -> Outside <$> readAt p <*> spreadAt s
                ReadInOwnQualifier s -> OwnQualifier <$> readAt p <*> spreadAt s
                ReadInSkippedForm -> Hidden <$> readAt p
                LocalInSkippedForm -> Just HiddenVariable
                SpreadTwice _ -> Nothing
              got = [one p | FreshNameScope p <- strayReads sc]
           in if got == want then Passed else FailedWith ("got " ++ show got)
