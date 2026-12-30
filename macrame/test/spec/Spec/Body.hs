{-# LANGUAGE MonoLocalBinds #-}

-- | Unit tests of reading bodies: head variables, @:@ chains with a
-- tail, and the sites of opaque code. Each test parses a body with
-- GHC's parser and reads it with some head variables and the tags of
-- "Spec.Term".
module Spec.Body
  ( -- * Tests
    bodyTests,

    -- * Helpers
    firstRhs,
  )
where

import Data.Char (isUpper)
import Data.Data (Data, gmapQ)
import Data.Foldable (asum, toList)
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Data.List (intercalate, isInfixOf, isPrefixOf, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Typeable (Typeable, cast)
import GHC.Data.FastString (LexicalFastString (..), fsLit)
import GHC.Hs (ConDecl (..), GRHS (..), GhcPs, LHsExpr)
import GHC.Types.Name.Occurrence
  ( OccName,
    isDataOcc,
    isTcOcc,
    isTvOcc,
    isVarOcc,
    mkDataOcc,
    mkVarOcc,
  )
import GHC.Types.Name.Reader (mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc (noSrcSpan)
import GHC.Utils.Outputable (Outputable, defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Clause
  ( Body (..),
    wholeBodyQuotation,
  )
import Macrame.Internal.Compat (fieldForm, h98RecordFields, prefixFields, recordFieldForm)
import Macrame.Internal.Compat qualified as Compat
import Macrame.Internal.Description (constrEntity, posConTag, recConTag)
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    EachProblem (..),
    LoopWordUse (..),
    MalformedEach (..),
    MalformedSpread (..),
    PatternSpreadProblem (..),
    ReservedName (..),
    ReservedUse (..),
    SpreadForm (..),
    SpreadProblem (..),
  )
import Macrame.Internal.Reader
  ( Got (..),
    Variables,
    readBodyDecls,
    readBodyExpr,
    readBodyType,
  )
import Macrame.Internal.Sort (Sort (Shape))
import Macrame.Internal.Term
  ( Elements (..),
    Hole (..),
    IdentSource (..),
    Identifier (..),
    LoopForm (..),
    Meaning (..),
    Node (..),
    SiteKind (..),
    Syntax (..),
    Term (..),
    Use (..),
    identical,
    noSyntaxInside,
    placeholderIndex,
    size,
    withHoles,
  )
import Macrame.Internal.Writer (writeDecls, writeExpr, writeType)
import Spec.Parse (parseModuleFlags, parseModuleText)
import Spec.Pattern (conS, expr, field, listOf, macroSort, tyS, varS)
import Spec.Session (Toolchain)
import Spec.Term (baseExtensions, describe, shown, tags, term, testModule)
import Spec.Term qualified as Snippet
import Spec.Test (Test (..), Verdict (..))

-- | How a body is written.
data Kind
  = -- | @x = (...)@
    ExprText
  | -- | @x = [t| ... |]@
    TypeText
  | -- | @x = [d| ... |]@, one declaration per line.
    DeclsText

-- | A body, as text.
data Source = Source {kind :: Kind, extensions :: [String], text :: [String]}

ex, ty :: String -> Source
ex s = Source ExprText [] [s]
ty s = Source TypeText [] [s]

decls :: [String] -> Source
decls = Source DeclsText []

-- | With more extensions.
with :: [String] -> Source -> Source
with xs s = s {extensions = xs}

-- | A head variable.
data HeadVar = HeadVar {spelling :: String, sort :: Sort}

type Vars = [HeadVar]

-- | Read a body with some head variables.
body :: Toolchain -> Vars -> Source -> IO (Either String Term)
body tc vs s = do
  r <- bodyRead tc vs s
  pure $
    r >>= \g -> case g of
      Got t -> Right t
      Rejected ds -> Left ("rejected: " ++ show (map describe (toList ds)))

-- | Read a body with some head variables: the term or the errors.
bodyRead :: Toolchain -> Vars -> Source -> IO (Either String (Got Term))
bodyRead tc vs s = do
  let extensions = baseExtensions ++ "TemplateHaskellQuotes" : s.extensions
  parsed <- parseModuleText tc extensions src
  pure $ case parsed >>= firstRhs of
    Nothing -> Left "does not parse"
    Just rhs -> case s.kind of
      ExprText -> got (readBodyExpr tags testModule variables rhs)
      TypeText -> case wholeBodyQuotation rhs of
        Just (TyBody _ t) -> got (readBodyType tags testModule variables t)
        _ -> Left "not a type quotation"
      DeclsText -> case wholeBodyQuotation rhs of
        Just (DeclsBody at ds) -> got (readBodyDecls tags testModule variables at ds)
        _ -> Left "not a declaration quotation"
  where
    src = "module Test where\n" ++ line ++ "\n"
    line = case s.kind of
      ExprText -> "x = (" ++ unwords s.text ++ ")"
      TypeText -> "x = [t| " ++ unwords s.text ++ " |]"
      DeclsText -> "x = [d|\n" ++ concatMap (\l -> "  " ++ l ++ "\n") s.text ++ "  |]"
    variables :: Variables
    variables = Map.fromList [(LexicalFastString (fsLit hv.spelling), hv.sort) | hv <- vs]
    got = Right . runIdentity

-- | The right side of the first binding.
firstRhs :: (Data a) => a -> Maybe (LHsExpr GhcPs)
firstRhs m = (\(GRHS _ _ e) -> e) <$> firstOf @(GRHS GhcPs (LHsExpr GhcPs)) m

firstOf :: forall b a. (Typeable b, Data a) => a -> Maybe b
firstOf x = case cast x of
  Just b -> Just b
  Nothing
    | noSyntaxInside x -> Nothing
    | otherwise -> asum (gmapQ (firstOf @b) x)

-- | The holes of opaque code: the kind of each site, and the term.
-- Here and below, pairs instead of records keep the tests short.
holeKinds :: Term -> [(SiteKind, String)]
holeKinds t = case t.node of
  Code c -> [(h.site, shown h.term) | h <- c.holes]
  _ -> []

-- | Every placeholder in the tree of opaque code, by its number.
placeholderSpaces :: Term -> [(Int, OccName)]
placeholderSpaces t = case t.node of
  Code c -> sortOn fst $ case c.syntax of
    ExprSyntax e -> placeholders e
    TySyntax s -> placeholders s
    DeclsSyntax ds -> placeholders ds
    AltSyntax m -> placeholders m
  _ -> []

placeholders :: forall a. (Data a) => a -> [(Int, OccName)]
placeholders x = case cast x of
  Just r -> [(n, rdrNameOcc r) | Just n <- [placeholderIndex r]]
  Nothing
    | noSyntaxInside x -> []
    | otherwise -> concat (gmapQ placeholders x)

bodyTest :: String -> IO (Either String ()) -> Test
bodyTest n act = Test ("body: " ++ n) (either FailedWith (const Passed) <$> act)

expect :: Bool -> String -> Either String ()
expect ok why = if ok then Right () else Left why

oneLine :: (Outputable a) => a -> String
oneLine = showSDocOneLine defaultSDocContext . ppr

-- | The constructor of a term's node.
nodeKind :: Term -> String
nodeKind t = case t.node of
  Ident _ -> "Ident"
  Lit _ -> "Lit"
  List _ -> "List"
  Tuple {} -> "Tuple"
  Unit -> "Unit"
  Annotated _ _ -> "Annotated"
  App _ _ -> "App"
  TypeForm _ -> "TypeForm"
  Use _ -> "Use"
  Bound _ -> "Bound"
  ConsChain {} -> "ConsChain"
  Node _ _ -> "Node"
  Spreading _ -> "Spreading"
  Unchecked _ -> "Unchecked"
  Loop _ -> "Loop"
  Code _ -> "Code"

-- | All body tests.
bodyTests :: Toolchain -> [Test]
bodyTests tc =
  neutralTests tc
    ++ consTests tc
    ++ exprSiteTests tc
    ++ typeSiteTests tc
    ++ declSiteTests tc
    ++ namespaceTests tc
    ++ noVariableTests tc
    ++ spreadTests tc
    ++ patternSpreadTests tc
    ++ spreadWriterTests tc
    ++ loopTests tc
    ++ clauseFormTests tc

-- Builders

-- | The name of a test about a body.
named :: Source -> String
named s = unwords s.text

-- | A body prints as this, and has this kind of node.
printsAs :: Toolchain -> Vars -> Source -> String -> String -> Test
printsAs tc vs s want nk = bodyTest (named s ++ " prints as " ++ want) $ do
  r <- body tc vs s
  pure $
    r >>= \t ->
      expect
        (shown t == want && nodeKind t == nk)
        ("got " ++ nodeKind t ++ " " ++ shown t)

-- | The sites of a body, in order.
sites :: Toolchain -> Vars -> Source -> [(SiteKind, String)] -> Test
sites tc vs s want = bodyTest ("sites: " ++ named s) $ do
  r <- body tc vs s
  pure $
    r >>= \t ->
      expect (holeKinds t == want) ("got " ++ show (holeKinds t) ++ " in " ++ shown t)

-- | Opaque code with no sites, or a term of another kind.
noSites :: Toolchain -> Vars -> Source -> String -> Test
noSites tc vs s nk = bodyTest ("no sites: " ++ named s) $ do
  r <- body tc vs s
  pure $
    r >>= \t ->
      expect
        (null (holeKinds t) && nodeKind t == nk)
        ("got " ++ nodeKind t ++ " " ++ shown t)

-- | The namespace of each placeholder, by number.
spaces :: Toolchain -> Vars -> Source -> [(Int, OccName -> Bool)] -> Test
spaces tc vs s want = bodyTest ("namespace: " ++ named s) $ do
  r <- body tc vs s
  pure $
    r >>= \t ->
      let got = placeholderSpaces t
          ok = [i == j && p o | ((i, o), (j, p)) <- zip got want]
       in expect
            (length got == length want && and ok)
            ("got " ++ show [(i, oneLine o) | (i, o) <- got])

-- Variables

vX, vY, vV, vVal, vT, vTy, vF, vName, vA, vCon, vGs, vAs, vK :: HeadVar
vX = HeadVar "x" expr
vY = HeadVar "y" expr
vV = HeadVar "v" expr
vVal = HeadVar "val" expr
vT = HeadVar "t" tyS
vTy = HeadVar "ty" tyS
vF = HeadVar "f" varS
vName = HeadVar "name" varS
vA = HeadVar "a" varS
vCon = HeadVar "T" conS
vGs = HeadVar "gs" (listOf expr)
vAs = HeadVar "as" (listOf tyS)
vK = HeadVar "k" macroSort

-- Neutral positions

neutralTests :: Toolchain -> [Test]
neutralTests tc =
  [ printsAs tc [vX, vY] (ex "(y, x)") "(<y>, <x>)" "Tuple",
    printsAs tc [vT] (ty "t") "<t>" "Bound",
    printsAs tc [vCon] (ty "T") "<T>" "Bound",
    printsAs tc [] (ex "(y, x)") "(y, x)" "Tuple",
    printsAs tc [vK, vX] (ex "expand k x") "expand k <x>" "Use",
    printsAs tc [vX, vT] (ex "(x :: t)") "(<x> :: <t>)" "Annotated",
    printsAs tc [vT] (ty "Maybe t") "Maybe <t>" "App",
    printsAs tc [] (ty "a :@ Opt") "a :@ Opt" "Ident",
    printsAs
      tc
      []
      (ex "\\w -> w :@ Opt")
      "{e: \\ w -> Hole%0 | Hole%0 = w :@ Opt}"
      "Code"
  ]

-- Chains with a tail

consTests :: Toolchain -> [Test]
consTests tc =
  [ printsAs tc [vX, vGs] (ex "x : gs") "<x> : <gs>" "ConsChain",
    -- Even with no variables: a use can have a list sort.
    printsAs tc [] (ex "x : expand h y") "x : (expand h y)" "ConsChain",
    printsAs tc [vX, vY, vGs] (ex "x : (y : gs)") "<x> : <y> : <gs>" "ConsChain",
    printsAs tc [vX, vGs] (ex "x : (gs :@ Opt)") "<x> : (<gs> :@ Opt)" "ConsChain",
    printsAs tc [] (ex "x : rest") "{e: x : rest}" "Code",
    printsAs tc [vX, vY] (ex "x : y : []") "[<x>, <y>]" "List",
    printsAs tc [vT, vAs] (ty "t : as") "<t> : <as>" "ConsChain",
    printsAs tc [] (ty "a : as") "{t: a : as}" "Code",
    bodyTest "x : gs is x : (gs), not x : hs" $ do
      r1 <- body tc vs (ex "x : gs")
      r2 <- body tc vs (ex "x : (gs)")
      r3 <- body tc vs (ex "x : hs")
      pure $ do
        p <- r1
        q <- r2
        s <- r3
        expect (identical p q) "x : (gs)"
        expect (not (identical p s)) "x : hs",
    bodyTest "size of x : gs" $ do
      r <- body tc [vX, vGs] (ex "x : gs")
      pure (r >>= \c -> expect (size c == 5) ("got " ++ show (size c))),
    bodyTest "write x : xs" $
      pure $ do
        let c = plain (ConsChain (ident "x" :| []) (ident "xs"))
        expect (fmap oneLine (writeExpr c) == Just "x : xs") "expression"
        expect (fmap oneLine (writeType c) == Just "x : xs") "type",
    bodyTest "a chain with a variable is not written" $ do
      r <- body tc [vX, vGs] (ex "x : gs")
      pure (r >>= \c -> expect (null (writeExpr c)) "written")
  ]
  where
    vs = [vX, vGs, HeadVar "hs" (listOf expr)]
    plain n = Term {at = noSrcSpan, metadata = [], node = n}
    ident s =
      plain . Ident $
        Identifier
          { name = mkRdrUnqual (mkVarOcc s),
            at = noSrcSpan,
            writtenIn = testModule,
            referent = Nothing,
            from = FromClause,
            meaning = NotLookedUp
          }

-- Sites in expressions

exprSiteTests :: Toolchain -> [Test]
exprSiteTests tc =
  [ sites tc [vX] (ex "x * 2") [(ExprSite, "<x>")],
    printsAs tc [vX] (ex "x * 2") "{e: Hole%0 * 2 | Hole%0 = <x>}" "Code",
    sites
      tc
      [HeadVar "a" expr, vF, vY]
      (ex "a `f` y")
      [(ExprSite, "<a>"), (OperatorSite, "<f>"), (ExprSite, "<y>")],
    sites tc [vF, vY] (ex "(`f` y)") [(OperatorSite, "<f>"), (ExprSite, "<y>")],
    sites tc [vF, vY] (ex "(y `f`)") [(ExprSite, "<y>"), (OperatorSite, "<f>")],
    sites tc [vX] (ex "\\x -> x") [(PatternSite, "<x>"), (ExprSite, "<x>")],
    sites
      tc
      [HeadVar "y" varS]
      (ex "\\y@(Just _) -> y")
      [(NameSite, "<y>"), (ExprSite, "<y>")],
    sites
      tc
      [vV, vCon, vA]
      (ex "case v of T a -> a")
      [(ExprSite, "<v>"), (NameSite, "<T>"), (PatternSite, "<a>"), (ExprSite, "<a>")],
    sites tc [vF] (with ["NamedFieldPuns"] (ex "C {f}")) [(NameSite, "<f>")],
    sites tc [vF, vV] (ex "C {f = v}") [(NameSite, "<f>"), (ExprSite, "<v>")],
    noSites tc [vF] (with ["OverloadedRecordDot"] (ex "r.f")) "Code",
    sites
      tc
      [vK, vX, vY]
      (ex "\\y -> expand k x")
      [(PatternSite, "<y>"), (ExprSite, "expand k <x>")],
    bodyTest "the macro of a use is never a variable" $ do
      r <- body tc [vK, vX, vY] (ex "\\y -> expand k x")
      pure $
        r >>= \c -> case c.node of
          Code cd
            | [_, h] <- cd.holes,
              Use u <- h.term.node ->
                expect (oneLine u.macro.name == "k") ("macro " ++ oneLine u.macro.name)
          _ -> Left ("got " ++ shown c),
    sites
      tc
      [vY, vT]
      (ex "\\y -> y :: t")
      [(PatternSite, "<y>"), (ExprSite, "<y>"), (TypeSite, "<t>")],
    sites tc [HeadVar "x" varS] (ex "'x") [(NameSite, "<x>")],
    sites tc [vCon] (ex "''T") [(NameSite, "<T>")],
    -- A quasi-quote is not looked into: its quoter is no site.
    noSites tc [HeadVar "q" varS] (with ["QuasiQuotes"] (ex "[q| some text |]")) "Code"
  ]

-- Sites in types

typeSiteTests :: Toolchain -> [Test]
typeSiteTests tc =
  [ noSites tc [vT] (ty "Maybe t") "App",
    sites
      tc
      [vA, vT]
      (ty "forall a. a -> t")
      [(NameSite, "<a>"), (TypeSite, "<a>"), (TypeSite, "<t>")],
    sites
      tc
      [HeadVar "x" tyS, vF, HeadVar "y" tyS]
      (ty "x `f` y")
      [(TypeSite, "<x>"), (OperatorSite, "<f>"), (TypeSite, "<y>")]
  ]

-- Sites in declarations

declSiteTests :: Toolchain -> [Test]
declSiteTests tc =
  [ -- The signature, the binding's name and the match's name.
    sites
      tc
      [vName, vTy, vVal]
      (decls ["name :: ty", "name = val"])
      [ (NameSite, "<name>"),
        (TypeSite, "<ty>"),
        (NameSite, "<name>"),
        (NameSite, "<name>"),
        (ExprSite, "<val>")
      ],
    bodyTest "declarations print with d:" $ do
      r <- body tc [vName, vVal] (decls ["name = val"])
      pure (r >>= \c -> expect ("{d: " `isPrefixOf` shown c) ("got " ++ shown c)),
    sites
      tc
      [vCon, vF, vTy]
      (decls ["data T = T { f :: ty }"])
      [(NameSite, "<T>"), (NameSite, "<T>"), (NameSite, "<f>"), (TypeSite, "<ty>")],
    sites tc [vCon] (decls ["instance C T"]) [(TypeSite, "<T>")],
    sites tc [vA] (decls ["class K a where"]) [(NameSite, "<a>")],
    sites tc [vName] (decls ["{-# INLINE name #-}"]) [(NameSite, "<name>")],
    sites tc [vName] (decls ["infixl 6 `name`"]) [(NameSite, "<name>")],
    sites tc [vK, vX] (th (decls ["expand k x"])) [(LineSite, "expand k <x>")],
    sites tc [vK, vX] (th (decls ["(expand k x)"])) [(LineSite, "expand k <x>")],
    sites tc [vK, vX] (th (decls ["$(expand k x)"])) [(ExprSite, "expand k <x>")],
    noSites tc [vK, vX] (th (decls ["$(foo)"])) "Code",
    sites tc [vK, vX] (th (ex "\\y -> [d| expand k x |]")) [(LineSite, "expand k <x>")]
  ]
  where
    th = with ["TemplateHaskell"]

-- Namespaces of placeholders

namespaceTests :: Toolchain -> [Test]
namespaceTests tc =
  [ spaces tc [vCon] (decls ["data T = T"]) [(0, isTcOcc), (1, isDataOcc)],
    spaces tc [vA] (decls ["class K a where"]) [(0, isTvOcc)],
    spaces
      tc
      [vName, vVal]
      (decls ["name = val"])
      [(0, isVarOcc), (1, isVarOcc), (2, isDataOcc)],
    spaces tc [vX] (ex "x * 2") [(0, isDataOcc)],
    spaces
      tc
      [HeadVar "a" expr, vF, vY]
      (ex "a `f` y")
      [(0, isDataOcc), (1, isDataOcc), (2, isDataOcc)],
    spaces
      tc
      [HeadVar "x" tyS, vF, HeadVar "y" tyS]
      (ty "x `f` y")
      [(0, isTcOcc), (1, isTvOcc), (2, isTcOcc)],
    spaces
      tc
      [vK, vX]
      (with ["TemplateHaskell"] (decls ["expand k x"]))
      [(0, isDataOcc)]
  ]

-- With no variables: the new sites never fire

noVariableTests :: Toolchain -> [Test]
noVariableTests tc =
  [ noSites tc [] (decls ["name :: ty", "name = val"]) "Code",
    noSites tc [] (decls ["data T = T { f :: ty }"]) "Code",
    noSites tc [] (decls ["class K a where"]) "Code",
    noSites tc [] (ex "\\x -> x") "Code",
    noSites tc [] (ex "a `f` b") "Code",
    noSites tc [] (ex "(`f` y)") "Code",
    noSites tc [] (ex "case v of T a -> a") "Code",
    noSites tc [] (ty "forall a. a -> t") "Code",
    noSites tc [] (ty "x `f` y") "Code",
    -- A nested line keeps its place among the holes.
    sites
      tc
      []
      (th (ex "\\y -> (expand h y, [d| expand k x |], expand h z)"))
      [(ExprSite, "expand h y"), (LineSite, "expand k x"), (ExprSite, "expand h z")],
    spaces
      tc
      []
      (th (ex "\\y -> (expand h y, [d| expand k x |], expand h z)"))
      [(0, isDataOcc), (1, isDataOcc), (2, isDataOcc)]
  ]
  where
    th = with ["TemplateHaskell"]

-- Spreads

-- | A problem, with what tells spreads and loop words apart.
problem :: Diagnostic -> String
problem d = case d of
  MalformedSpread p -> case p.problem of
    Misplaced f -> "Misplaced " ++ form f
    InOtherForm -> "InOtherForm"
    InParentheses -> "InParentheses"
    InStructure -> "InStructure"
    MarkedField f -> "MarkedField " ++ form f
    InExpand f -> "InExpand " ++ form f
    SpreadInPattern p' -> case p' of
      NotConstructorArgument -> "NotConstructorArgument"
      OperandNotAName -> "OperandNotAName"
      InDefinition -> "InDefinition"
      InHiddenForm -> "InHiddenForm"
      InGenerator -> "InGenerator"
  MalformedEach p -> case p.problem of
    EachNotInFront -> "EachNotInFront"
    LoopLineNotSignature -> "LoopLineNotSignature"
    EachNotOutermost -> "EachNotOutermost"
    BadLoopQualifier -> "BadLoopQualifier"
    FallibleGenerator _ -> "FallibleGenerator"
    GuardedRepetition -> "GuardedRepetition"
    EachPatternNotOne -> "EachPatternNotOne"
    NoQualifier -> "NoQualifier"
  ReservedName p | LoopWordMisused _ u <- p.use -> case u of
    LoopBound -> "LoopBound"
    LoopAsName -> "LoopAsName"
    LoopAsTag -> "LoopAsTag"
    LoopNamedMacro -> "LoopNamedMacro"
  _ -> describe d
  where
    form f = case f of
      LowerSpread -> "spread"
      UpperSpread -> "Spread"

-- | A body that does not read, with these problems.
rejects :: Toolchain -> Vars -> Source -> [String] -> Test
rejects tc vs s want = bodyTest ("rejects: " ++ named s) $ do
  r <- bodyRead tc vs s
  pure $
    r >>= \g -> case g of
      Rejected ds ->
        let got = map problem (toList ds)
         in expect (got == want) ("got " ++ show got)
      Got t -> Left ("read: " ++ shown t)

vFs, vCs :: HeadVar
vFs = HeadVar "fs" (listOf field)
vCs = HeadVar "cs" (listOf (Shape constrEntity))

spreadTests :: Toolchain -> [Test]
spreadTests tc =
  [ -- In a part.
    printsAs tc [vGs] (ex "f (spread gs)") "f (spread <gs>)" "App",
    printsAs tc [vGs] (ex "f ((spread gs))") "f (spread <gs>)" "App",
    printsAs tc [vGs] (ex "[1, spread gs]") "[1, spread <gs>]" "List",
    printsAs tc [vGs] (ex "(x, spread gs)") "(x, spread <gs>)" "Tuple",
    printsAs tc [] (ex "f (spread [a, b])") "f (spread [a, b])" "App",
    printsAs tc [vGs] (ex "f (spread (x : gs))") "f (spread (x : <gs>))" "App",
    printsAs tc [vAs] (ty "T (spread as)") "T (spread <as>)" "App",
    printsAs tc [vAs] (ty "[Int, spread as]") "[Int, spread <as>]" "List",
    printsAs tc [vAs] (ty "[spread as]") "[spread <as>]" "List",
    printsAs tc [vAs] (ty "(Int, spread as)") "(Int, spread <as>)" "Tuple",
    printsAs tc [vGs] (ex "1 :@ Opt (spread gs)") "1 :@ Opt (spread <gs>)" "Lit",
    bodyTest "a spread is a Spreading" $ do
      r <- body tc [vGs] (ex "f (spread gs)")
      pure $
        r >>= \t -> case t.node of
          App _ (a :| []) -> expect (nodeKind a == "Spreading") ("got " ++ nodeKind a)
          _ -> Left ("got " ++ shown t),
    -- In opaque code.
    sites tc [vGs] (ex "\\y -> f y (spread gs)") [(SpreadSite ExprElements, "<gs>")],
    sites tc [vGs] (ex "\\y -> [y, spread gs]") [(SpreadSite ExprElements, "<gs>")],
    sites tc [vGs] (ex "\\y -> (y, spread gs)") [(SpreadSite ExprElements, "<gs>")],
    sites
      tc
      [vAs]
      (decls ["data T = T Int (spread as)"])
      [(SpreadSite TypeElements, "<as>")],
    sites
      tc
      [vAs]
      (decls ["x :: P '[Int, spread as]"])
      [(SpreadSite TypeElements, "<as>")],
    sites tc [vAs] (decls ["x :: (Int, spread as)"]) [(SpreadSite TypeElements, "<as>")],
    sites
      tc
      [vAs]
      (decls ["data T = T deriving (Show, spread as)"])
      [(SpreadSite TypeElements, "<as>")],
    sites
      tc
      [vAs]
      (decls ["f :: (Show a, spread as) => a"])
      [(SpreadSite TypeElements, "<as>")],
    sites tc [vAs] (decls ["f :: (spread as) => a"]) [(SpreadSite TypeElements, "<as>")],
    sites tc [vAs] (decls ["f :: spread as => a"]) [(SpreadSite TypeElements, "<as>")],
    sites
      tc
      [vAs]
      (fam (decls ["type instance F (spread as) = Int"]))
      [(SpreadSite TypeElements, "<as>")],
    sites
      tc
      [vFs]
      (decls ["data T = T {spread :: fs}"])
      [(SpreadSite FieldElements, "<fs>")],
    sites
      tc
      [vFs]
      (gadt (decls ["data T where C :: {spread :: fs} -> T"]))
      [(SpreadSite FieldElements, "<fs>")],
    sites
      tc
      [vCs]
      (decls ["data T = A | Spread cs"])
      [(SpreadSite ConstructorElements, "<cs>")],
    sites
      tc
      [vCs]
      (decls ["data T = Spread (expand k cs)"])
      [(SpreadSite ConstructorElements, "expand k <cs>")],
    -- Misplaced, and the order of the problems.
    rejects tc [vGs] (ex "spread gs") ["Misplaced spread"],
    rejects tc [vGs] (ex "(spread gs)") ["Misplaced spread"],
    rejects tc [vGs, vY] (ex "spread gs y") ["Misplaced spread"],
    rejects tc [vGs] (ex "x + spread gs") ["Misplaced spread"],
    rejects tc [vGs] (ex "\\y -> spread gs") ["Misplaced spread"],
    rejects tc [vAs] (decls ["f :: spread as -> Int"]) ["Misplaced spread"],
    rejects tc [vAs] (decls ["data T = (spread as) :+ Int"]) ["Misplaced spread"],
    rejects tc [vGs] (ex "R {f = spread gs}") ["Misplaced spread"],
    rejects tc [vGs] (ex "R {spread = gs}") ["Misplaced spread"],
    rejects tc [] (ex "[Spread x]") ["Misplaced Spread"],
    rejects tc [] (ex "[(Spread x)]") ["Misplaced Spread"],
    rejects tc [] (ex "\\(Spread x) -> x") ["NotConstructorArgument"],
    rejects tc [vAs] (decls ["newtype T = Spread as"]) ["Misplaced Spread"],
    rejects tc [vAs] (decls ["data T = Spread !a b"]) ["Misplaced Spread"],
    rejects
      tc
      [vAs]
      (gadt (decls ["data T where Spread :: Int -> T"]))
      ["Misplaced Spread"],
    rejects tc [vGs] (ex "[spread (spread gs)]") ["InOtherForm"],
    rejects tc [vGs] (ex "[a .. spread gs]") ["InOtherForm"],
    rejects tc [vGs] (ex "[spread gs | _ <- ys]") ["InOtherForm"],
    rejects tc [vGs] (ex "(x, , spread gs)") ["InOtherForm"],
    rejects tc [vGs] (with ["UnboxedTuples"] (ex "(# x, spread gs #)")) ["InOtherForm"],
    rejects tc [vAs] (ex "f @(spread as)") ["InOtherForm"],
    rejects tc [vGs] (ex "[(spread gs)]") ["InParentheses"],
    rejects tc [vGs] (ex "(x, (spread gs))") ["InParentheses"],
    rejects tc [vAs] (ty "[Int, (spread as)]") ["InParentheses"],
    rejects tc [vAs] (decls ["f :: (Show a, (spread as)) => a"]) ["InParentheses"],
    rejects tc [vAs] (decls ["f :: ((spread as)) => a"]) ["InParentheses"],
    rejects
      tc
      [vAs]
      (decls ["data T = T deriving (Show, (spread as))"])
      ["InParentheses"],
    rejects tc [vAs] (decls ["data T = T !(spread as)"]) ["MarkedField spread"],
    rejects
      tc
      [vAs]
      (decls ["data T = T {-# UNPACK #-} (spread as)"])
      ["MarkedField spread"],
    rejects tc [vFs] (decls ["data T = T {spread :: !fs}"]) ["MarkedField spread"],
    rejects tc [vCs] (decls ["data T = Spread !cs"]) ["MarkedField Spread"],
    rejects tc [vK, vGs] (ex "expand k (spread gs)") ["InExpand spread"],
    rejects tc [vK, vGs] (ex "\\y -> expand k (spread gs)") ["InExpand spread"],
    rejects tc [vK] (ex "expand k (Spread x)") ["InExpand Spread"],
    rejects tc [vAs] (ty "Maybe (expand k (spread as))") ["InExpand spread"],
    -- Loop words used as names.
    rejects tc [] (ex "[x, spread]") ["LoopAsName"],
    rejects tc [] (ty "Either Int spread") ["LoopAsName"],
    rejects tc [] (ex "(spread) x") ["LoopAsName"],
    rejects tc [] (ex "\\spread -> 1") ["LoopAsName"],
    rejects tc [] (decls ["spread = 1"]) ["LoopAsName"],
    rejects tc [] (ex "case x of Spread a b -> a") ["LoopAsName"],
    rejects tc [] (ex "x :@ Spread") ["LoopAsTag"],
    rejects tc [vX] (ex "expand spread x") ["LoopNamedMacro"],
    rejects tc [] (decls ["data T = T {spread, x :: Int}"]) ["LoopAsName"],
    printsAs tc [] (ex "L.spread x") "L.spread x" "App",
    -- Not in clause mode: ordinary names.
    bodyTest "outside a clause, spread is a name" $ do
      r <- term tc (Snippet.ex "f (spread xs)")
      pure $
        r >>= \t -> case t.node of
          App _ (a :| []) -> expect (nodeKind a == "App") ("got " ++ nodeKind a)
          _ -> Left ("got " ++ shown t),
    bodyTest "outside a clause, spread can be an argument of expand" $ do
      r <- term tc (Snippet.ex "spread xs")
      pure (r >>= \t -> expect (nodeKind t == "App") ("got " ++ nodeKind t))
  ]
  where
    fam = with ["TypeFamilies"]
    gadt = with ["GADTs"]

-- Spread in a pattern

patternSpreadTests :: Toolchain -> [Test]
patternSpreadTests tc =
  [ -- The allowed form: a site.
    sites tc [] (ex "\\(C (Spread x)) -> x") [(SpreadSite PatternElements, "x")],
    sites tc [] (ex "\\(C ((Spread (x)))) -> x") [(SpreadSite PatternElements, "x")],
    sites
      tc
      [vA, vGs]
      (ex "\\(C a (Spread gs)) -> 1")
      [(SpreadSite PatternElements, "<gs>"), (PatternSite, "<a>")],
    sites
      tc
      []
      (abstractions (ex "\\(C @t (Spread x)) -> 1"))
      [(SpreadSite PatternElements, "x")],
    sites
      tc
      []
      (ex "\\(C (Spread x) (Spread y)) -> 1")
      [(SpreadSite PatternElements, "x"), (SpreadSite PatternElements, "y")],
    -- A loop word is no operand.
    rejects tc [] (ex "\\(C (Spread each)) -> 1") ["LoopAsName"],
    -- One per reason. The first one is with the misplaced spreads.
    rejects tc [] (ex "\\(C (Spread _)) -> 1") ["OperandNotAName"],
    rejects tc [] (decls ["C (Spread x) = 1"]) ["InDefinition"],
    rejects tc [] (arrows (ex "proc (C (Spread x)) -> f -< 1")) ["InHiddenForm"],
    rejects tc [vGs] (ex "each [1 | C (Spread x) <- gs]") ["InGenerator"],
    -- The order of the reasons.
    rejects tc [] (ex "\\(Spread _) -> 1") ["NotConstructorArgument"],
    rejects tc [] (decls ["Spread _ = 1"]) ["InDefinition"],
    rejects tc [vGs] (ex "each [1 | Spread _ <- gs]") ["InGenerator"],
    rejects
      tc
      [vGs]
      (arrows (ex "proc y -> f -< each [1 | Spread _ <- gs]"))
      ["InHiddenForm"],
    rejects tc [] (synonyms (decls ["pattern P x = Spread x"])) ["InHiddenForm"],
    -- What a binding defines depends on where it is.
    sites tc [] (ex "let C (Spread x) = 1 in x") [(SpreadSite PatternElements, "x")],
    sites
      tc
      []
      (decls ["f = 1 where C (Spread x) = 1"])
      [(SpreadSite PatternElements, "x")],
    rejects tc [] (decls ["class K a where C (Spread x) = 1"]) ["InDefinition"],
    -- A line that is a use is no splice.
    sites
      tc
      [vK]
      (decls ["expand k (\\(C (Spread x)) -> x)"])
      [(LineSite, "expand k {e: \\ (C Hole%0) -> x | Hole%0 = x}")],
    rejects tc [] (th (decls ["f (\\(C (Spread x)) -> x)"])) ["InHiddenForm"],
    -- With the reader's other errors.
    rejects
      tc
      []
      (ex "\\(Spread x) spread -> 1")
      ["NotConstructorArgument", "LoopAsName"],
    rejects
      tc
      []
      (ex "\\(Spread x) (C (Spread y)) -> 1")
      ["NotConstructorArgument"],
    rejects
      tc
      [vGs]
      (ex "each [1 | C (Spread x) <- gs, x > 0]")
      ["InGenerator", "BadLoopQualifier"],
    rejects
      tc
      []
      (ex "each (\\(Spread y) -> 1)")
      ["NotConstructorArgument", "EachNotInFront"],
    rejects
      tc
      []
      (decls ["x `each` (Spread y) = 1"])
      ["NotConstructorArgument", "EachNotInFront"],
    -- In the lets of a loop, only the spread is left out.
    rejects
      tc
      [vGs]
      (ex "each [1 | x <- gs, let { C (Spread y) = x; Each = 1; D each = 2 }]")
      ["LoopAsName", "LoopAsName"],
    -- After :@ in a generator, a spread is not a tag.
    rejects tc [vGs] (ex "each [x | x :@ Spread a <- gs]") ["InGenerator"],
    rejects tc [vGs] (ex "each [x | x :@ Spread <- gs]") ["LoopAsTag"],
    -- The lets of a loop are left to the checker, and so is the allowed
    -- form in what repeats.
    loopReads "each [1 | x <- gs, let C (Spread y) = x]",
    loopReads "each [\\(C (Spread y)) -> x | x <- gs]",
    rejects tc [vGs] (ex "each [\\(Spread y) -> x | x <- gs]") ["NotConstructorArgument"],
    -- Not in clause mode: an ordinary constructor.
    bodyTest "outside a clause, Spread is a constructor in a pattern" $ do
      r <- term tc (Snippet.ex "(case v of Spread (expand f -> n) -> n)")
      pure $
        r >>= \t ->
          expect (map fst (holeKinds t) == [ExprSite]) ("got " ++ show (holeKinds t)),
    bodyTest "outside a clause, Spread x in a pattern is no site" $ do
      r <- term tc (Snippet.ex "(case v of C (Spread x) -> x)")
      pure (r >>= \t -> expect (null (holeKinds t)) ("got " ++ show (holeKinds t)))
  ]
  where
    abstractions = with ["TypeAbstractions"]
    arrows = with ["Arrows"]
    synonyms = with ["PatternSynonyms"]
    th = with ["TemplateHaskell"]
    loopReads s = bodyTest ("reads: " ++ s) $ do
      r <- body tc [vGs] (ex s)
      pure (r >>= \t -> expect (nodeKind t == "Unchecked") ("got " ++ nodeKind t))

-- Loops

loopTests :: Toolchain -> [Test]
loopTests tc =
  [ -- The comprehension, where a part goes.
    printsAs tc [vGs] (ex "each [x | x <- gs]") "each [x | x <- gs]" "Unchecked",
    printsAs tc [vGs] (ex "(each [x | x <- gs])") "each [x | x <- gs]" "Unchecked",
    printsAs
      tc
      [vGs]
      (with ["MonadComprehensions"] (ex "each [x | x <- gs]"))
      "each [x | x <- gs]"
      "Unchecked",
    printsAs tc [vGs, vY] (ex "each [x | x <- gs] y") "each [x | x <- gs] <y>" "App",
    printsAs tc [vGs] (ex "1 : each [x | x <- gs]") "1 : each [x | x <- gs]" "ConsChain",
    printsAs
      tc
      [vGs]
      (ex "f (spread (each [x | x <- gs]))")
      "f (spread each [x | x <- gs])"
      "App",
    -- Sites in code.
    sites tc [vGs] (ex "\\y -> each [x | x <- gs]") [(ExprSite, "each [x | x <- gs]")],
    sites
      tc
      [vCs]
      (decls ["each f C | C <- cs = 1"])
      [(LoopSite EquationForm, "each {f C = 1 | C <- cs}")],
    sites
      tc
      [vCs]
      (decls ["each f C | C <- cs = 1", "each g C | C <- cs = 2"])
      [ (LoopSite EquationForm, "each {f C = 1 | C <- cs}"),
        (LoopSite EquationForm, "each {g C = 2 | C <- cs}")
      ],
    sites
      tc
      [vCs]
      (ex "let each f C | C <- cs = 1 in f")
      [(LoopSite EquationForm, "each {f C = 1 | C <- cs}")],
    sites
      tc
      [vCs]
      (lambdaCase (ex "\\case Each C | C <- cs -> 1"))
      [(LoopSite AlternativeForm, "each {C -> 1 | C <- cs}")],
    sites
      tc
      [vCs]
      (lambdaCase (ex "\\case Each C a | C <- cs -> a"))
      [(LoopSite AlternativeForm, "each {C a -> a | C <- cs}")],
    sites
      tc
      [vFs]
      (decls ["each [f :: Int | f <- fs]"])
      [(LoopSite SignatureForm, "each {f :: Int | f <- fs}")],
    -- The form: the first problem.
    rejects tc [vGs] (ex "each gs") ["EachNotInFront"],
    rejects tc [vGs, vY] (ex "each gs y") ["EachNotInFront"],
    rejects tc [vGs] (ex "\\y -> each gs") ["EachNotInFront"],
    rejects tc [] (decls ["each = 1"]) ["EachNotInFront"],
    rejects tc [vCs] (decls ["each _ x | C <- cs = x"]) ["EachNotInFront"],
    rejects tc [vCs] (decls ["x `each` y | C <- cs = x"]) ["EachNotInFront"],
    rejects tc [vCs] (decls ["each f C | C <- cs = 1 | True = 2"]) ["GuardedRepetition"],
    rejects tc [] (lambdaCase (ex "\\case Each x y | x > 0 -> 1")) ["EachPatternNotOne"],
    rejects tc [] (lambdaCase (ex "\\case Each x y -> 1")) ["EachPatternNotOne"],
    rejects tc [vGs] (ex "each [x | x <- gs, x > 0, Each y <- gs]") ["BadLoopQualifier"],
    rejects tc [] (decls ["each f x = x"]) ["NoQualifier"],
    rejects tc [vFs] (decls ["each [f | f <- fs]"]) ["LoopLineNotSignature"],
    rejects tc [vGs] (ex "each [spread x | x <- gs]") ["InOtherForm"],
    -- The patterns of the qualifiers: every problem, in order.
    rejects
      tc
      [vGs]
      (ex "each [x | Each x <- gs, each <- gs]")
      ["EachNotOutermost", "LoopAsName"],
    rejects tc [vGs] (ex "each [x | x <- gs, let Each y = x]") ["EachNotOutermost"],
    -- Each anywhere else.
    rejects tc [] (ex "\\(Each x) -> x") ["EachNotOutermost"],
    rejects
      tc
      [vCs]
      (lambdaCase (ex "\\case Each a : as | C <- cs -> 1"))
      ["EachNotOutermost"],
    rejects
      tc
      []
      (lambdaCase (ex "\\cases (Each x) y | x <- y -> 1"))
      ["EachNotOutermost"],
    -- A marker between bindings counts no node, and is not in the text.
    bodyTest "a marker counts no node" $ do
      apart <- body tc [] (ex "let { f 1 = 1; f :: Int -> Int; f _ = 2 } in f")
      together <- body tc [] (ex "let { f :: Int -> Int; f 1 = 1; f _ = 2 } in f")
      pure $ do
        a <- apart
        b <- together
        expect (size a == size b) ("got " ++ show (size a, size b))
        expect (not ("Apart" `isInfixOf` shown a)) ("got " ++ shown a),
    -- Not in clause mode: ordinary names.
    bodyTest "outside a clause, each is a name" $ do
      r <- term tc (Snippet.ex "each [x | x <- xs]")
      pure (r >>= \t -> expect (nodeKind t == "App") ("got " ++ nodeKind t))
  ]
  where
    lambdaCase = with ["LambdaCase"]

-- | A body whose spread sites get the elements given, written.
spreadWrites :: Toolchain -> Vars -> Source -> [Term] -> String -> Test
spreadWrites tc vs s es want =
  bodyTest ("write: " ++ named s ++ " with " ++ show (length es)) $ do
    r <- body tc vs s
    pure $
      r >>= \t -> case t.node of
        Code c ->
          let filled = t {node = Code (withHoles (map put c.holes) c)}
           in case written filled of
                Just w -> expect (w == want) ("wrote " ++ w)
                Nothing -> Left "not written"
        _ -> Left ("not code: " ++ shown t)
  where
    put h = case h.site of
      SpreadSite _ -> Hole h.site (plainT (List es))
      _ -> h
    written x = case s.kind of
      ExprText -> oneLine <$> writeExpr x
      TypeText -> oneLine <$> writeType x
      DeclsText -> intercalate "; " . map oneLine <$> writeDecls x

plainT :: Node -> Term
plainT n = Term {at = noSrcSpan, metadata = [], node = n}

nameT :: String -> Term
nameT s =
  plainT . Ident $
    Identifier
      { name = mkRdrUnqual (if any isUpper (take 1 s) then mkDataOcc s else mkVarOcc s),
        at = noSrcSpan,
        writtenIn = testModule,
        referent = Nothing,
        from = FromClause,
        meaning = NotLookedUp
      }

spreadWriterTests :: Toolchain -> [Test]
spreadWriterTests tc =
  [ spreadWrites tc [vGs] (ex "\\y -> f y (spread gs)") [] "\\ y -> f y",
    spreadWrites tc [vGs] (ex "\\y -> f y (spread gs)") [a, b] "\\ y -> f y a b",
    spreadWrites tc [vGs] (ex "\\y -> f y (spread gs)") [app] "\\ y -> f y (g a)",
    spreadWrites tc [vGs] (ex "\\y -> [y, spread gs]") [a] "\\ y -> [y, a]",
    spreadWrites tc [vGs] (ex "\\y -> (y, spread gs)") [] "\\ y -> y",
    -- On one line, GHC's printer puts two spaces after the comma here.
    spreadWrites tc [vGs] (ex "\\y -> (y, spread gs)") [a] "\\ y -> (y,  a)",
    spreadWrites tc [vGs] (ex "\\y -> (spread gs, spread gs)") [] "\\ y -> ()",
    spreadWrites tc [vAs] (decls ["x :: T (spread as)"]) [] "x :: T",
    spreadWrites tc [vAs] (decls ["x :: T (spread as)"]) [tA, tB] "x :: T A B",
    spreadWrites tc [vAs] (decls ["x :: P [spread as]"]) [] "x :: P []",
    spreadWrites tc [vAs] (decls ["x :: P [spread as]"]) [tA] "x :: P [A]",
    spreadWrites tc [vAs] (decls ["x :: P [spread as]"]) [tA, tB] "x :: P [A, B]",
    spreadWrites tc [vAs] (decls ["x :: P '[spread as]"]) [] "x :: P '[]",
    spreadWrites tc [vAs] (decls ["x :: P '[spread as]"]) [tA] "x :: P '[A]",
    spreadWrites tc [vAs] (decls ["x :: (Int, spread as)"]) [] "x :: Int",
    spreadWrites tc [vAs] (decls ["x :: (spread as, spread as)"]) [] "x :: ()",
    spreadWrites tc [vAs] (decls ["f :: spread as => a"]) [] "f :: () => a",
    spreadWrites
      tc
      [vAs]
      (decls ["f :: (Show a, spread as) => a"])
      [tA]
      "f :: (Show a, A) => a",
    spreadWrites
      tc
      [vAs]
      (decls ["data T = T deriving (spread as)"])
      []
      "data T = T deriving ()",
    spreadWrites
      tc
      [vAs]
      (decls ["data T = T Int (spread as)"])
      [tA, tB]
      "data T = T Int A B",
    spreadWrites
      tc
      [vAs]
      (with ["TypeFamilies"] (decls ["type instance F (spread as) = Int"]))
      [tA, tB]
      "type instance F A B = Int",
    spreadWrites
      tc
      [vFs]
      (decls ["data T = T {spread :: fs}"])
      [fieldT "x" tA, fieldT "y" tB]
      "data T = T {x :: A, y :: B}",
    spreadWrites
      tc
      [vFs]
      (with ["GADTs"] (decls ["data T where C :: {spread :: fs} -> T"]))
      [fieldT "x" tA]
      "data T where C :: {x :: A} -> T",
    spreadWrites
      tc
      [vCs]
      (decls ["data T = Spread cs"])
      [posT "A" [tB], recT "C" [fieldT "x" tA]]
      "data T = A B | C {x :: A}",
    spreadWrites tc [vCs] (decls ["data T = Spread cs"]) [recT "C" []] "data T = C {}",
    -- One positional field that is a spread: not a Spread constructor.
    spreadWrites tc [vAs] (decls ["data T = T (spread as)"]) [] "data T = T",
    spreadWrites tc [vAs] (decls ["data T = T (spread as)"]) [tA] "data T = T A",
    -- The arguments of a constructor pattern.
    spreadWrites tc [] (ex "\\(C (Spread xs)) -> 1") [] "\\ (C) -> 1",
    spreadWrites tc [] (ex "\\(C (Spread xs)) -> 1") [a] "\\ (C a) -> 1",
    spreadWrites tc [] (ex "\\(C (Spread xs)) -> 1") [a, b] "\\ (C a b) -> 1",
    spreadWrites tc [] (ex "\\(C x (Spread xs) y) -> 1") [a, b] "\\ (C x a b y) -> 1",
    spreadWrites
      tc
      []
      (with ["TypeAbstractions"] (ex "\\(C @t (Spread xs)) -> 1"))
      [a, b]
      "\\ (C @t a b) -> 1",
    bodyTest "write: a pattern spread out of a constructor is not written" $ do
      r <- body tc [vA] (ex "\\a -> 1")
      pure $
        r >>= \t -> case t.node of
          Code c ->
            let spread _ = Hole (SpreadSite PatternElements) (plainT (List [a]))
             in expect
                  (null (writeExpr t {node = Code (withHoles (map spread c.holes) c)}))
                  "written"
          _ -> Left ("not code: " ++ shown t),
    bodyTest "write: a spread that is not a list is not written" $ do
      r <- body tc [vGs] (ex "\\y -> f y (spread gs)")
      pure $
        r >>= \t -> case t.node of
          Code c ->
            let wrong h = Hole h.site (nameT "z")
             in expect
                  (null (writeExpr t {node = Code (withHoles (map wrong c.holes) c)}))
                  "written"
          _ -> Left ("not code: " ++ shown t)
  ]
  where
    a = nameT "a"
    b = nameT "b"
    app = plainT (App (nameT "g") (a :| []))
    tA = nameT "A"
    tB = nameT "B"
    fieldT l t = plainT (Annotated (nameT l) t)
    posT c ts = plainT (Node (posConTag noSrcSpan) [nameT c, plainT (List ts)])
    recT c fs = plainT (Node (recConTag noSrcSpan) [nameT c, plainT (List fs)])

-- The forms of fields

-- | The forms of the fields of the first constructor of a declaration.
fieldForms :: Toolchain -> [String] -> String -> [String] -> Test
fieldForms tc flags decl want = bodyTest ("field forms: " ++ decl) $ do
  parsed <- parseModuleFlags tc flags ("module Test where\n" ++ decl ++ "\n")
  pure $ case parsed >>= firstOf @(ConDecl GhcPs) of
    Just ConDeclH98 {con_args = args}
      | Just fs <- prefixFields args -> check (map (form . fieldForm) fs)
      | Just (Const fs) <- h98RecordFields Const args ->
          check (map (form . recordFieldForm) fs)
    _ -> Left "no constructor"
  where
    check got = expect (got == want) ("got " ++ show got)
    form f = case f of
      Compat.PlainField t -> "plain " ++ oneLine t
      Compat.BangField t -> "marked " ++ oneLine t

clauseFormTests :: Toolchain -> [Test]
clauseFormTests tc =
  [ fieldForms
      tc
      []
      "data T = T Int !Int ~Int {-# UNPACK #-} !Int {-# NOUNPACK #-} Int"
      ["plain Int", "marked Int", "marked Int", "marked Int", "marked Int"],
    fieldForms tc [] "data T = T (Maybe Int)" ["plain (Maybe Int)"],
    fieldForms tc ["-haddock"] "data T = T Int -- ^ A doc." ["plain Int"],
    fieldForms tc [] "data R = R {a :: Int, b :: !Int}" ["plain Int", "marked Int"]
  ]
