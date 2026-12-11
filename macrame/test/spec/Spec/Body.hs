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

import Data.Data (Data, gmapQ)
import Data.Foldable (asum, toList)
import Data.Functor.Identity (Identity (..))
import Data.List (isPrefixOf, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Typeable (Typeable, cast)
import GHC.Data.FastString (LexicalFastString (..), fsLit)
import GHC.Hs (GRHS (..), GhcPs, LHsExpr)
import GHC.Types.Name.Occurrence
  ( OccName,
    isDataOcc,
    isTcOcc,
    isTvOcc,
    isVarOcc,
    mkVarOcc,
  )
import GHC.Types.Name.Reader (mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc (noSrcSpan)
import GHC.Utils.Outputable (Outputable, defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Clause (Body (..), wholeBodyQuotation)
import Macrame.Internal.Reader
  ( Got (..),
    Variables,
    readBodyDecls,
    readBodyExpr,
    readBodyType,
  )
import Macrame.Internal.Sort (Sort)
import Macrame.Internal.Term
  ( Code (..),
    Hole (..),
    Identifier (..),
    Node (..),
    SiteKind (..),
    Syntax (..),
    Term (..),
    Use (..),
    identical,
    noSyntaxInside,
    placeholderIndex,
    size,
  )
import Macrame.Internal.Writer (writeExpr, writeType)
import Spec.Parse (parseModuleText)
import Spec.Pattern (conS, expr, listOf, macroSort, tyS, varS)
import Spec.Session (Toolchain)
import Spec.Term (baseExtensions, describe, shown, tags, testModule)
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
    got r = case runIdentity r of
      Got t -> Right t
      Rejected ds -> Left ("rejected: " ++ show (map describe (toList ds)))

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
            referent = Nothing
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
