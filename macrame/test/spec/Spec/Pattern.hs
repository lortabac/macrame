-- | Unit tests of reading heads. Each test parses @macro m <patterns>
-- = 1@ with GHC's parser and reads the patterns against made-up sorts,
-- with made-up tags and shapes.
module Spec.Pattern
  ( -- * Tests
    patternTests,

    -- * Helpers
    readHeadText,
    expr,
    tyS,
    varS,
    conS,
    strS,
    listOf,
    field,
    desc,
    meta,
    tree,
    wrap,
    emptyS,
    macroSort,
    sortVariable,
    tagRef,
    shapeDecls,
    dataDescS,
    lookups,
  )
where

import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import GHC.Data.FastString (LexicalFastString (..), fsLit)
import GHC.Hs (GhcPs, HsModule (..), LPat)
import GHC.Parser.Annotation (LocatedN, getLocA, noLocA)
import GHC.Types.Name.Occurrence (mkDataOcc, mkTcOcc, occNameString)
import GHC.Types.Name.Reader (RdrName (..), mkRdrUnqual)
import GHC.Types.SrcLoc (SrcSpan (..), srcSpanStartCol, srcSpanStartLine, unLoc)
import GHC.Unit.Module (moduleNameString)
import GHC.Utils.Outputable (Outputable, SDoc, defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Clause (Clause (..), Collection (..), Group (..), collect)
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    HeadProblem (..),
    LoopWord (..),
    LoopWordUse (..),
    MalformedMacroHead (..),
    MalformedShape (..),
    Mismatch (..),
    ReservedName (..),
    ReservedUse (..),
    ShapeProblem (..),
    Shown (..),
    SortMismatch (..),
    SortProblem (..),
    TagReason (..),
    TwoSorts (..),
    WrongFieldCount (..),
    location,
  )
import Macrame.Internal.Pattern
  ( Env (..),
    Form (..),
    Head (..),
    Lookups (..),
    Pattern (..),
    PiecePattern (..),
    Position (..),
    Variable (name, sort),
    pprPattern,
    readHead,
    variablesOf,
  )
import Macrame.Internal.Reader (TagLookup (..))
import Macrame.Internal.Scope (Entity (..))
import Macrame.Internal.Signature (BlockReason (..), Blocker (..), Verdict (..))
import Macrame.Internal.Sort
  ( Leaf (..),
    MacroSort (..),
    Result (..),
    ShapeDecl (..),
    Sort (..),
    SortVariable (..),
    Tag (..),
    pprSort,
  )
import Macrame.Internal.Stub (sortsModule)
import Macrame.Internal.Term (TagRef (..))
import Spec.Parse (parseModuleText)
import Spec.Session (Toolchain)
import Spec.Term (describe, moduleNamed, testModule)
import Spec.Test (Test (..))
import Spec.Test qualified as Spec

-- Sorts

expr, tyS, varS, conS, strS :: Sort
expr = Leaf ExprSort
tyS = Leaf TySort
varS = Leaf VarSort
conS = Leaf ConSort
strS = Leaf StrSort

listOf :: Sort -> Sort
listOf = List

field :: Sort
field = Annotated varS tyS

-- | A shape of the tests.
shapeNamed :: String -> Sort
shapeNamed = Shape . typeEntity

desc, meta, tree, wrap, emptyS :: Sort
desc = shapeNamed "Desc"
meta = shapeNamed "Meta"
tree = shapeNamed "Tree"
wrap = shapeNamed "Wrap"
emptyS = shapeNamed "Empty"

macroSort :: Sort
macroSort = Macro MacroSort {parameters = [expr], result = Returns expr}

sortVariable :: Sort
sortVariable = Variable (SortVariable (LexicalFastString (fsLit "a")))

typeEntity :: String -> Entity
typeEntity = Entity testModule . mkTcOcc

conEntity :: String -> Entity
conEntity = Entity testModule . mkDataOcc

-- | A tag, as a term would refer to it.
tagRef :: String -> String -> TagRef
tagRef c t =
  TagRef
    { written = noLocA (mkRdrUnqual (mkDataOcc c)),
      constructor = conEntity c,
      shape = typeEntity t
    }

-- Tags and shapes

-- | The shapes the tests know. Meta has the tags of "Spec.Term" too.
-- Empty has no tags.
shapeDecls :: [ShapeDecl]
shapeDecls =
  [ decl "Desc" [("Record", [conS, listOf field]), ("Sum", [conS, listOf conS])],
    decl
      "Meta"
      ( [("Optional", []), ("Key", [strS]), ("Default", [expr]), ("Nest", [desc])]
          ++ [(t, []) | t <- ["Opt", "A", "B", "C", "T"]]
      ),
    decl "Tree" [("Leaf", [varS]), ("Node", [listOf tree])],
    decl "Wrap" [("Wrap", [expr])],
    decl "Empty" [],
    decl "Blocked" [("Blk", [])]
  ]
  where
    decl n ts =
      ShapeDecl
        { name = typeEntity n,
          tags = [Tag {name = conEntity c, fields = fs} | (c, fs) <- ts]
        }

-- | The shapes of descOf's result, in the module of the sorts.
sortsDecls :: [ShapeDecl]
sortsDecls =
  [ decl "DataDesc" [("DataDesc", [conS, listOf constrS])],
    decl "Constr" [("PosCon", [conS, listOf tyS]), ("RecCon", [conS, listOf field])]
  ]
  where
    decl n ts =
      ShapeDecl
        { name = Entity sortsModule (mkTcOcc n),
          tags =
            [Tag {name = Entity sortsModule (mkDataOcc c), fields = fs} | (c, fs) <- ts]
        }
    constrS = Shape (Entity sortsModule (mkTcOcc "Constr"))

-- | The sort of descOf's result.
dataDescS :: Sort
dataDescS = Shape (Entity sortsModule (mkTcOcc "DataDesc"))

-- | The type of each tag the tests know.
tagTypes :: [(String, String)]
tagTypes = [(toString' t.name, toString' d.name) | d <- shapeDecls, t <- d.tags]
  where
    toString' e = occNameString e.occ

-- | The name of a tag, without a qualifier M or Shapes.
tagName :: LocatedN RdrName -> Maybe String
tagName n = case unLoc n of
  Unqual o -> Just (occNameString o)
  Qual m o | moduleNameString m `elem` ["M", "Shapes"] -> Just (occNameString o)
  _ -> Nothing

-- | Look a tag up: in full, or (for a tag at a shape) without reading
-- its type.
lookupTag :: Bool -> LocatedN RdrName -> Identity TagLookup
lookupTag full n = Identity $ case tagName n of
  Just "Just"
    | full ->
        TagBadShape
          ( MalformedShape
              MkMalformedShape
                { at = getLocA n,
                  shape = Unqual (mkTcOcc "Maybe"),
                  problem = TypeParameters
                }
              :| []
          )
    | otherwise -> IsTag (Entity (moduleNamed "GHC.Maybe") (mkDataOcc "Just")) maybeType
  Just "Amb" ->
    TagAmbiguous (conEntity "Amb") (Entity (moduleNamed "B") (mkDataOcc "Amb") :| [])
  Just "P" -> TagRejected TagPatternSynonym
  Just "DI" -> TagRejected TagFamilyInstance
  Just s | Just t <- lookup s tagTypes -> IsTag (conEntity s) (typeEntity t)
  Just s
    | d : _ <- [d | d <- sortsDecls, any (\t -> occNameString t.name.occ == s) d.tags] ->
        IsTag (Entity sortsModule (mkDataOcc s)) d.name
  _ -> TagRejected TagNotFound
  where
    maybeType = Entity (moduleNamed "GHC.Maybe") (mkTcOcc "Maybe")

-- | A shape, read. Blocked has a field not in scope.
lookupShape :: LocatedN RdrName -> Entity -> Identity (Verdict ShapeDecl)
lookupShape n e
  | occNameString e.occ == "Blocked" =
      pure (Blocked (Blocker {at = Just (getLocA n), reason = notInScope} :| []))
  | otherwise = pure $ case [d | d <- shapeDecls ++ sortsDecls, d.name == e] of
      d : _ -> Readable d
      [] -> Unreadable (unknownShape :| [])
  where
    notInScope = NameNotInScope (mkRdrUnqual (mkTcOcc "Feild"))
    unknownShape =
      MalformedShape
        MkMalformedShape {at = getLocA n, shape = Unqual e.occ, problem = TypeParameters}

lookups :: Lookups Identity
lookups =
  Lookups {tag = lookupTag True, constructor = lookupTag False, shape = lookupShape}

env :: Env Identity
env = Env {lookups, here = testModule, shown = Shown . ppr}

-- Reading

-- | The extensions every test has.
baseExtensions :: [String]
baseExtensions =
  [ "TypeOperators",
    "DataKinds",
    "BangPatterns",
    "ViewPatterns",
    "TypeAbstractions",
    "UnboxedTuples",
    "MagicHash",
    "PatternSynonyms",
    "NPlusKPatterns",
    "TemplateHaskell",
    "ExplicitNamespaces",
    "RequiredTypeArguments"
  ]

-- | Where the patterns start: line 2, after @macro m @.
patternColumn :: Int
patternColumn = 9

-- | The patterns of @macro m <text> = 1@.
headPatterns :: Toolchain -> [String] -> String -> IO (Either String [LPat GhcPs])
headPatterns tc extensions text = do
  parsed <-
    parseModuleText
      tc
      (baseExtensions ++ extensions)
      ("module Test where\nmacro m " ++ text ++ " = 1\n")
  pure $ case parsed of
    Nothing -> Left "does not parse"
    Just m -> case (collect m.hsmodDecls).groups of
      g : _ | c :| _ <- g.clauses -> Right c.patterns
      [] -> Left "no clause"

-- | Read a head written as text against some sorts.
readHeadText ::
  Toolchain -> [String] -> [Sort] -> String -> IO (Either String (Verdict Head))
readHeadText tc extensions sorts text = do
  r <- headPatterns tc extensions text
  pure $
    r >>= \ps ->
      if length ps == length sorts
        then Right (runIdentity (readHead env (zipWith Position sorts ps)))
        else Left ("got " ++ show (length ps) ++ " patterns")

-- Checks

patternTest :: String -> IO (Either String ()) -> Test
patternTest n act =
  Test ("pattern: " ++ n) (either Spec.FailedWith (const Spec.Passed) <$> act)

expect :: Bool -> String -> Either String ()
expect ok why = if ok then Right () else Left why

oneLine :: (Outputable a) => a -> String
oneLine = showSDocOneLine defaultSDocContext . ppr

render :: SDoc -> String
render = showSDocOneLine defaultSDocContext

-- | A head that reads.
readable ::
  Toolchain ->
  [String] ->
  [Sort] ->
  String ->
  (Head -> Either String ()) ->
  IO (Either String ())
readable tc extensions sorts text k = do
  r <- readHeadText tc extensions sorts text
  pure $
    r >>= \v -> case v of
      Readable h -> k h
      Unreadable ds -> Left ("unreadable: " ++ show (map describeP (toList ds)))
      Blocked _ -> Left "blocked"

-- | Reads, and prints like this.
reads' :: Toolchain -> String -> [Sort] -> String -> String -> Test
reads' tc n sorts text want = readsWith tc n [] sorts text want

readsWith :: Toolchain -> String -> [String] -> [Sort] -> String -> String -> Test
readsWith tc n extensions sorts text want = patternTest n $
  readable tc extensions sorts text $ \h ->
    let got = printed h in expect (got == want) ("got " ++ got)

printed :: Head -> String
printed h = unwords (map (render . pprPattern) h.patterns)

-- | Reads, and binds these variables to these sorts.
binds :: Toolchain -> String -> [Sort] -> String -> [(String, Sort)] -> Test
binds tc n sorts text want = patternTest n $
  readable tc [] sorts text $ \h ->
    let got =
          [ (oneLine f, render (pprSort v.sort))
          | (LexicalFastString f, v) <- Map.toList h.variables
          ]
        wanted = [(x, render (pprSort s)) | (x, s) <- want]
        same = all (`elem` got) wanted && length got == length wanted
     in expect same ("got " ++ show got)

-- | The forms of the patterns, outermost.
hasForms :: Toolchain -> String -> [Sort] -> String -> [String] -> Test
hasForms tc n sorts text want = patternTest n $
  readable tc [] sorts text $ \h ->
    let got = map (formName . (.form)) h.patterns
     in expect (got == want) ("got " ++ show got)

formName :: Form -> String
formName f = case f of
  Wild -> "Wild"
  Var _ -> "Var"
  As _ _ -> "As"
  Tagged _ _ -> "Tagged"
  ListOf _ -> "ListOf"
  Cons _ _ -> "Cons"
  TupleOf {} -> "TupleOf"
  UnitOf -> "UnitOf"
  AnnotatedBy _ _ -> "AnnotatedBy"
  NodeOf _ _ -> "NodeOf"
  LitOf _ -> "LitOf"
  ConOf _ _ -> "ConOf"

-- | Does not read, with these errors.
failsWith :: Toolchain -> String -> [Sort] -> String -> [String] -> Test
failsWith tc n sorts text want = failsWithX tc n [] sorts text want

failsWithX :: Toolchain -> String -> [String] -> [Sort] -> String -> [String] -> Test
failsWithX tc n extensions sorts text want = patternTest n $ do
  r <- readHeadText tc extensions sorts text
  pure $
    r >>= \v -> case v of
      Unreadable ds ->
        let got = map describeP (toList ds) in expect (got == want) ("got " ++ show got)
      Readable h -> Left ("read as " ++ printed h)
      Blocked _ -> Left "blocked"

-- | A diagnostic, with what tells the cases apart.
describeP :: Diagnostic -> String
describeP d = case d of
  MalformedMacroHead p -> case p.problem of
    PatternNotAllowed (Shown t) -> "PatternNotAllowed " ++ render t
    NoMacroName -> "NoMacroName"
  SortMismatch p -> case p.problem of
    Mismatch m | Shown t <- m.found -> "Mismatch " ++ kindOf (render t)
    TwoSorts t -> "TwoSorts " ++ oneLine t.name
    AnnotationNotAVariable _ -> "AnnotationNotAVariable"
    WrongFieldCount w ->
      unwords ["WrongFieldCount", oneLine w.tag, show w.declared, show w.given]
    _ -> "SortMismatch"
  ReservedName p -> case p.use of
    LoopWordMisused w u -> loopUse u ++ " " ++ loopWord w
    _ -> "ReservedName"
  _ -> describe d
  where
    -- The kind comes after the last comma.
    kindOf t = reverse (takeWhile (/= ',') (reverse t))
    loopUse u = case u of
      LoopBound -> "LoopBound"
      LoopAsName -> "LoopAsName"
      LoopAsTag -> "LoopAsTag"
      LoopNamedMacro -> "LoopNamedMacro"
    loopWord w = case w of
      Each -> "each"
      Spread -> "spread"
      EachCon -> "Each"
      SpreadCon -> "Spread"

-- | Where a span starts, on line 2: the column in the patterns' text.
columnIn :: SrcSpan -> Maybe Int
columnIn s = case s of
  RealSrcSpan r _ | srcSpanStartLine r == 2 -> Just (srcSpanStartCol r - patternColumn)
  _ -> Nothing

-- | The column of a piece of the patterns' text.
columnOf :: String -> String -> Int
columnOf needle hay = length (takeWhile (not . (needle `isPrefixOf`)) (tailsOf hay))
  where
    tailsOf xs = case xs of
      [] -> [[]]
      _ : rest -> xs : tailsOf rest

-- Tests

-- | All pattern tests.
patternTests :: Toolchain -> [Test]
patternTests tc =
  everySortTests tc
    ++ listTests tc
    ++ tupleTests tc
    ++ annotationTests tc
    ++ shapeTests tc
    ++ conTests tc
    ++ strTests tc
    ++ exprTests tc
    ++ tyTests tc
    ++ macroTests tc
    ++ notAllowedTests tc
    ++ metadataTests tc
    ++ reservedTests tc
    ++ repeatedTests tc
    ++ severalTests tc
    ++ clauseHeadTests tc

everySortTests :: Toolchain -> [Test]
everySortTests tc =
  [ binds tc "a variable" [expr] "x" [("x", expr)],
    hasForms tc "a wildcard" [conS] "_" ["Wild"],
    binds
      tc
      "an as-pattern"
      [Tuple expr tyS []]
      "x@(a, b)"
      [("x", Tuple expr tyS []), ("a", expr), ("b", tyS)],
    hasForms tc "metadata" [expr] "(x :@ Optional)" ["Tagged"],
    binds
      tc
      "metadata with fields"
      [expr]
      "(x :@ Key k :@ Default d)"
      [("x", expr), ("k", strS), ("d", expr)],
    reads' tc "(x :@ A) :@ B is x :@ A :@ B" [expr] "((x :@ A) :@ B)" "x :@ A :@ B",
    reads' tc "x :@ (Key k)" [expr] "(x :@ (Key k))" "x :@ Key k",
    binds tc "(p :: (t))" [Annotated varS tyS] "(p :: (t))" [("p", varS), ("t", tyS)],
    reads' tc "metadata on a list" [listOf expr] "([a, b] :@ A)" "[a, b] :@ A",
    binds tc "a variable at a shape" [desc] "d" [("d", desc)],
    hasForms tc "a wildcard at a shape" [desc] "_" ["Wild"]
  ]

listTests :: Toolchain -> [Test]
listTests tc =
  [ binds tc "[a, b]" [listOf varS] "[a, b]" [("a", varS), ("b", varS)],
    hasForms tc "[]" [listOf varS] "[]" ["ListOf"],
    binds tc "a : as" [listOf varS] "(a : as)" [("a", varS), ("as", listOf varS)],
    reads' tc "a : b : cs is right-associated" [listOf expr] "(a : b : cs)" "a : b : cs",
    patternTest "a : b : cs nests to the right" $
      readable tc [] [listOf expr] "(a : b : cs)" $ \h -> case map (.form) h.patterns of
        [Cons _ rest] | Cons _ _ <- rest.form -> Right ()
        _ -> Left ("got " ++ printed h),
    reads' tc "a : [b]" [listOf expr] "(a : [b])" "a : [b]",
    failsWith tc "a tuple at a list" [listOf expr] "(a, b)" ["Mismatch  a tuple pattern"],
    failsWith
      tc
      "(:) a b at a list"
      [listOf expr]
      "((:) a b)"
      ["Mismatch  a constructor pattern"]
  ]

tupleTests :: Toolchain -> [Test]
tupleTests tc =
  [ hasForms tc "a pair" [Tuple expr expr []] "(a, b)" ["TupleOf"],
    binds
      tc
      "a triple"
      [Tuple expr tyS [varS]]
      "(a, b, c)"
      [("a", expr), ("b", tyS), ("c", varS)],
    hasForms tc "()" [Unit] "()" ["UnitOf"],
    failsWith
      tc
      "a pair at a triple"
      [Tuple expr expr [expr]]
      "(a, b)"
      ["Mismatch  a tuple pattern"],
    failsWith tc "() at Var" [varS] "()" ["Mismatch  a unit pattern"]
  ]

annotationTests :: Toolchain -> [Test]
annotationTests tc =
  [ binds tc "(p :: t)" [Annotated varS tyS] "(p :: t)" [("p", varS), ("t", tyS)],
    hasForms tc "(p :: _)" [Annotated varS tyS] "(p :: _)" ["AnnotatedBy"],
    failsWith
      tc
      "(p :: T) at Var ::: Con"
      [Annotated varS conS]
      "(p :: T)"
      ["AnnotationNotAVariable"],
    failsWith
      tc
      "(p :: Maybe t)"
      [Annotated varS tyS]
      "(p :: Maybe t)"
      ["AnnotationNotAVariable"],
    failsWith
      tc
      "(p :: t :@ A)"
      [Annotated varS tyS]
      "(p :: t :@ A)"
      ["AnnotationNotAVariable"],
    failsWith
      tc
      "(p :: forall a. a)"
      [Annotated varS tyS]
      "(p :: forall a. a)"
      ["AnnotationNotAVariable"],
    patternTest "(a :: t) (b :: t): one variable, two places" $
      readable tc [] [Annotated varS tyS, Annotated varS tyS] "(a :: t) (b :: t)" $ \h ->
        let ts = [v | v <- h.occurrences, oneLine (unLoc v.name) == "t"]
         in expect (length ts == 2 && Map.size h.variables == 3) "wrong variables",
    failsWith tc "(p :: t) at Var" [varS] "(p :: t)" ["Mismatch  an annotated pattern"]
  ]

shapeTests :: Toolchain -> [Test]
shapeTests tc =
  [ binds tc "Record T fs" [desc] "(Record T fs)" [("T", conS), ("fs", listOf field)],
    hasForms tc "Record T fs is a node" [desc] "(Record T fs)" ["NodeOf"],
    patternTest "Shapes.Record is Record" $
      readable tc [] [desc] "(Shapes.Record T fs)" $ \h -> case map (.form) h.patterns of
        [NodeOf r _] -> expect (r.constructor == conEntity "Record") "another tag"
        _ -> Left ("got " ++ printed h),
    failsWith tc "Record T" [desc] "(Record T)" ["WrongFieldCount Record 2 1"],
    patternTest "Record T: at the tag" $ do
      r <- readHeadText tc [] [desc] "(Record T)"
      pure $
        r >>= \v -> case v of
          Unreadable (d :| []) -> expect (columnIn (location d) == Just 1) "wrong place"
          _ -> Left "not one error",
    failsWith
      tc
      "Just x at a shape"
      [desc]
      "(Just x)"
      ["Mismatch  a constructor pattern"],
    failsWith tc "a misspelled tag" [desc] "(Recrod T fs)" ["UnknownTag TagNotFound"],
    failsWith tc "a pattern synonym" [desc] "(P x)" ["UnknownTag TagPatternSynonym"],
    failsWith
      tc
      "a family instance constructor"
      [desc]
      "(DI x)"
      ["UnknownTag TagFamilyInstance"],
    failsWith tc "an ambiguous tag" [desc] "(Amb x)" ["AmbiguousTag"],
    reads' tc "nested nodes" [tree] "(Node [Leaf v, t])" "Node [Leaf v, t]",
    patternTest "nested nodes are nodes" $
      readable tc [] [tree] "(Node [Leaf v, t])" $ \h -> case map (.form) h.patterns of
        [NodeOf _ [l]] | ListOf (x : _) <- l.form, NodeOf _ _ <- x.form -> Right ()
        _ -> Left ("got " ++ printed h),
    binds tc "a newtype tag" [wrap] "(Wrap e)" [("e", expr)],
    patternTest "x :@ Nest (Record T fs)" $
      readable tc [] [expr] "(x :@ Nest (Record T fs))" $ \h ->
        case map (.form) h.patterns of
          [Tagged _ (q :| [])] | [f] <- q.fields, NodeOf _ _ <- f.form -> Right ()
          _ -> Left ("got " ++ printed h)
  ]

conTests :: Toolchain -> [Test]
conTests tc =
  [ binds tc "T at Con" [conS] "T" [("T", conS)],
    binds tc "t at Con" [conS] "t" [("t", conS)],
    failsWith tc "T a at Con" [conS] "(T a)" ["Mismatch  a constructor pattern"],
    failsWith tc "M.T at Con" [conS] "M.T" ["Mismatch  a qualified name"],
    failsWith tc "T at Var" [varS] "T" ["Mismatch  a constructor pattern"],
    failsWith tc "(:+) at Con" [conS] "(:+)" ["Mismatch  a constructor pattern"],
    failsWith tc "Each at Con" [conS] "Each" ["LoopBound Each"],
    failsWith tc "Each x at Con" [conS] "(Each x)" ["LoopAsName Each"]
  ]

strTests :: Toolchain -> [Test]
strTests tc =
  [ hasForms tc "\"s\" at Str" [strS] "\"s\"" ["LitOf"],
    failsWith tc "1 at Str" [strS] "1" ["Mismatch  a literal pattern"],
    failsWith tc "'c' at Str" [strS] "'c'" ["Mismatch  a literal pattern"]
  ]

exprTests :: Toolchain -> [Test]
exprTests tc =
  [ reads' tc "1" [expr] "1" "1",
    reads' tc "(-1)" [expr] "(-1)" "-1",
    readsWith tc "NegativeLiterals -1" ["NegativeLiterals"] [expr] "(-1)" "-1",
    reads' tc "0x10" [expr] "0x10" "0x10",
    reads' tc "2.5" [expr] "2.5" "2.5",
    reads' tc "'c'" [expr] "'c'" "'c'",
    reads' tc "\"s\"" [expr] "\"s\"" "\"s\"",
    hasForms tc "Just x" [expr] "(Just x)" ["ConOf"],
    hasForms tc "Nothing" [expr] "Nothing" ["ConOf"],
    reads' tc "M.C x" [expr] "(M.C x)" "M.C x",
    hasForms tc "(a, b) at Expr" [expr] "(a, b)" ["TupleOf"],
    hasForms tc "() at Expr" [expr] "()" ["UnitOf"],
    hasForms tc "[a, b] at Expr" [expr] "[a, b]" ["ListOf"],
    binds tc "a : as at Expr" [expr] "(a : as)" [("a", expr), ("as", listOf expr)],
    binds tc "(p :: t) at Expr" [expr] "(p :: t)" [("p", expr), ("t", tyS)],
    hasForms tc "(,) a b" [expr] "((,) a b)" ["ConOf"],
    failsWith tc "1 at Var" [varS] "1" ["Mismatch  a literal pattern"]
  ]

tyTests :: Toolchain -> [Test]
tyTests tc =
  [ binds tc "Maybe t" [tyS] "(Maybe t)" [("t", tyS)],
    hasForms tc "T at Ty" [tyS] "T" ["ConOf"],
    hasForms tc "(a, b) at Ty" [tyS] "(a, b)" ["TupleOf"],
    binds tc "[a] at Ty" [tyS] "[a]" [("a", tyS)],
    hasForms tc "[] at Ty" [tyS] "[]" ["ListOf"],
    binds tc "p : ps at Ty" [tyS] "(p : ps)" [("p", tyS), ("ps", listOf tyS)],
    hasForms tc "3 at Ty" [tyS] "3" ["LitOf"],
    hasForms tc "\"s\" at Ty" [tyS] "\"s\"" ["LitOf"],
    binds tc "(p :: k) at Ty" [tyS] "(p :: k)" [("p", tyS), ("k", tyS)]
  ]

macroTests :: Toolchain -> [Test]
macroTests tc =
  [ binds tc "k at a macro" [macroSort] "k" [("k", macroSort)],
    hasForms tc "_ at a macro" [macroSort] "_" ["Wild"],
    hasForms tc "k :@ A at a macro" [macroSort] "(k :@ A)" ["Tagged"],
    failsWith tc "(a, b) at a macro" [macroSort] "(a, b)" ["Mismatch  a tuple pattern"],
    failsWith tc "1 at a macro" [macroSort] "1" ["Mismatch  a literal pattern"],
    failsWith tc "C x at a macro" [macroSort] "(C x)" ["Mismatch  a constructor pattern"],
    binds tc "k at a sort variable" [sortVariable] "k" [("k", sortVariable)],
    hasForms tc "_ at a sort variable" [sortVariable] "_" ["Wild"],
    hasForms tc "k :@ A at a sort variable" [sortVariable] "(k :@ A)" ["Tagged"],
    failsWith
      tc
      "(a, b) at a sort variable"
      [sortVariable]
      "(a, b)"
      ["Mismatch  a tuple pattern"],
    failsWith
      tc
      "1 at a sort variable"
      [sortVariable]
      "1"
      ["Mismatch  a literal pattern"],
    failsWith
      tc
      "C x at a sort variable"
      [sortVariable]
      "(C x)"
      ["Mismatch  a constructor pattern"]
  ]

notAllowedTests :: Toolchain -> [Test]
notAllowedTests tc =
  [ no "!x" "!x",
    no "~x" "~x",
    no "(v -> p)" "(v -> p)",
    no "(Rec {})" "Rec {}",
    no "(x :| xs)" "x :| xs",
    no "(x `Pair` y)" "x `Pair` y",
    no "(x M.:@ y)" "x M.:@ y",
    no "(n+1)" "n+1",
    no "(# a, b #)" "(# a, b #)",
    no "@a" "@a",
    no "(type a)" "(type a)",
    no "1#" "1#",
    patternTest "C @t x: at the whole pattern" $ do
      r <- readHeadText tc [] [expr] "(C @t x)"
      pure $
        r >>= \v -> case v of
          Unreadable (d@(MalformedMacroHead _) :| []) ->
            expect (columnIn (location d) == Just 1) "wrong place"
          Unreadable ds -> Left ("got " ++ show (map describeP (toList ds)))
          _ -> Left "read"
  ]
  where
    no text shownText =
      failsWith
        tc
        ("not allowed: " ++ text)
        [expr]
        text
        ["PatternNotAllowed " ++ shownText]

metadataTests :: Toolchain -> [Test]
metadataTests tc =
  [ failsWith tc "x :@ y" [expr] "(x :@ y)" ["NotATag"],
    failsWith tc "x :@ 3" [expr] "(x :@ 3)" ["NotATag"],
    failsWith tc "x :@ (A :@ B)" [expr] "(x :@ (A :@ B))" ["NotATag"],
    failsWith tc "x :@ A : xs" [listOf expr] "(x :@ A : xs)" ["MixedOperator :"],
    failsWith tc "x : xs :@ A" [listOf expr] "(x : xs :@ A)" ["MixedOperator :"],
    failsWith tc "x :@ A :| y" [expr] "(x :@ A :| y)" ["MixedOperator :|"],
    failsWith tc "x :@ A `Pair` y" [expr] "(x :@ A `Pair` y)" ["MixedOperator Pair"],
    failsWith tc "x :@ A M.:@ y" [expr] "(x :@ A M.:@ y)" ["MixedOperator M.:@"],
    failsWith tc "x :@ Just 1" [expr] "(x :@ Just 1)" ["MalformedShape"],
    failsWith tc "x :@ Spread" [expr] "(x :@ Spread)" ["LoopAsTag Spread"],
    failsWith tc "x :@ Key" [expr] "(x :@ Key)" ["WrongFieldCount Key 1 0"],
    failsWith
      tc
      "x :@ Optional 1"
      [expr]
      "(x :@ Optional 1)"
      ["WrongFieldCount Optional 0 1"],
    patternTest "x :@ Blk: blocked at the tag" $ do
      r <- readHeadText tc [] [expr] "(x :@ Blk)"
      pure $
        r >>= \v -> case v of
          Blocked (b :| [])
            | NameNotInScope n <- b.reason ->
                expect
                  (oneLine n == "Feild" && (columnIn =<< b.at) == Just blkColumn)
                  "wrong blocker"
          _ -> Left "not blocked"
  ]

-- | Where the tag of @(x :\@ Blk)@ is.
blkColumn :: Int
blkColumn = columnOf "Blk" "(x :@ Blk)"

reservedTests :: Toolchain -> [Test]
reservedTests tc =
  [ failsWith tc "each" [expr] "each" ["LoopBound each"],
    failsWith tc "spread" [expr] "spread" ["LoopBound spread"],
    failsWith tc "each@x" [expr] "each@x" ["LoopBound each"],
    failsWith tc "(p :: each)" [Annotated varS tyS] "(p :: each)" ["LoopBound each"],
    failsWith tc "Each x at Expr" [expr] "(Each x)" ["LoopAsName Each"],
    failsWith tc "Spread x at Expr" [expr] "(Spread x)" ["LoopAsName Spread"],
    failsWith tc "Each at Var" [varS] "Each" ["LoopAsName Each"],
    failsWith tc "Each x at a shape" [desc] "(Each x)" ["LoopAsTag Each"],
    hasForms tc "L.Each x is a constructor test" [expr] "(L.Each x)" ["ConOf"]
  ]

repeatedTests :: Toolchain -> [Test]
repeatedTests tc =
  [ patternTest "x x at Expr, Expr" $
      readable tc [] [expr, expr] "x x" $ \h ->
        expect (length h.occurrences == 2 && Map.size h.variables == 1) "wrong variables",
    failsWith tc "x x at Expr, [Expr]" [expr, listOf expr] "x x" ["TwoSorts x"],
    patternTest "x x: at the second" $ do
      r <- readHeadText tc [] [expr, listOf expr] "x x"
      pure $
        r >>= \v -> case v of
          Unreadable (d :| []) -> expect (columnIn (location d) == Just 2) "wrong place"
          _ -> Left "not one error",
    binds tc "(x :@ Key k) k" [expr, strS] "(x :@ Key k) k" [("x", expr), ("k", strS)],
    failsWith tc "x@(x, y): two sorts" [Tuple expr expr []] "x@(x, y)" ["TwoSorts x"],
    occurrences "x@(a :@ Key k)" [expr] "x@(a :@ Key k)" ["x", "a", "k"],
    occurrences "(a :: t)" [Annotated varS tyS] "(a :: t)" ["a", "t"]
  ]
  where
    occurrences n sorts text want = patternTest ("variablesOf " ++ n) $
      readable tc [] sorts text $ \h ->
        let got = [oneLine (unLoc v.name) | p <- h.patterns, v <- variablesOf p]
         in expect (got == want) ("got " ++ show got)

severalTests :: Toolchain -> [Test]
severalTests tc =
  [ failsWith
      tc
      "several errors"
      [varS, expr, desc]
      "[a] !b (Recrod x)"
      ["Mismatch  a list pattern", "PatternNotAllowed !b", "UnknownTag TagNotFound"],
    failsWith
      tc
      "two sorts next to another error"
      [varS, expr, listOf expr]
      "[a] x x"
      ["Mismatch  a list pattern", "TwoSorts x"],
    patternTest "an error and a blocker" $ do
      r <- readHeadText tc [] [varS, expr] "[a] (x :@ Blk)"
      pure $
        r >>= \v -> case v of
          Blocked _ -> Right ()
          _ -> Left "not blocked"
  ]

clauseHeadTests :: Toolchain -> [Test]
clauseHeadTests tc =
  [ stray "macro each x = 1" "macro each x = 1",
    stray "macro spread = 1" "macro spread = 1"
  ]
  where
    stray n text = patternTest ("clause head: " ++ n) $ do
      parsed <- parseModuleText tc [] ("module Test where\n" ++ text ++ "\n")
      pure $ case parsed of
        Nothing -> Left "does not parse"
        Just m ->
          let c = collect m.hsmodDecls
           in case (c.groups, c.stray) of
                ([], [d@(ReservedName p)])
                  | LoopWordMisused _ LoopNamedMacro <- p.use ->
                      expect (columnIn (location d) == Just (-2)) "wrong place"
                (_, ds) -> Left ("got " ++ show (map describeP ds))
