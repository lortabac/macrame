{-# LANGUAGE MonoLocalBinds #-}

-- | Unit tests of expansion. Each test parses a module with macro
-- clauses and uses, reads and checks them with made-up sorts, and
-- expands a use.
module Spec.Expand
  ( -- * Tests
    expandTests,
  )
where

import Data.Data (Data, gmapQ)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List (intercalate, nub)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Typeable (cast)
import GHC.Hs
  ( GhcPs,
    HsDecl (..),
    HsExpr (..),
    HsModule (..),
    HsUntypedSplice (..),
    LHsDecl,
    LHsExpr,
    SpliceDecl (..),
    SpliceDecoration (..),
  )
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Types.Name.Occurrence (mkVarOcc, occNameString)
import GHC.Types.Name.Reader (RdrName, mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    SrcSpan (..),
    noSrcSpan,
    srcSpanStartCol,
    srcSpanStartLine,
    unLoc,
  )
import GHC.Utils.Outputable (Outputable, defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Bodies (MacroBody (..))
import Macrame.Internal.Check
  ( Env (..),
    MacroLookup (..),
    UsePlace (..),
    checkBody,
    checkUse,
  )
import Macrame.Internal.Clause
  ( Body (..),
    Collection (..),
    Definition (..),
    Equation (..),
    Group (..),
    Status (..),
    collect,
  )
import Macrame.Internal.Coverage (Coverage (..))
import Macrame.Internal.Diagnostic (Diagnostic, Shown (..))
import Macrame.Internal.Expand
  ( ExpandEnv (..),
    Outcome (..),
    Rewritten (..),
    bindingSpans,
    clauseTable,
    expandModule,
    expandUse,
    normalise,
  )
import Macrame.Internal.Heads (MacroHeads (..))
import Macrame.Internal.Pattern
  ( Head (..),
    Lookups (..),
    Position (..),
    Variable (..),
    readHead,
  )
import Macrame.Internal.Pattern qualified as Pattern
import Macrame.Internal.Reader
  ( Got (..),
    readBodyDecls,
    readBodyExpr,
    readBodyType,
    readExprUse,
    readTypeUse,
  )
import Macrame.Internal.Report (message)
import Macrame.Internal.Scope (Entity (..))
import Macrame.Internal.Signature (ReadyMacro (..))
import Macrame.Internal.Signature qualified as Signature
import Macrame.Internal.Sort (MacroSort (..), Result (..), Sort)
import Macrame.Internal.Sort qualified as Sort
import Macrame.Internal.Term
  ( Identifier (..),
    Node (..),
    Piece (..),
    Sorted (..),
    Term (..),
    Use (..),
    WrittenAs (..),
    erase,
    pprTerm,
  )
import Macrame.Internal.Uses (isOutermostUse)
import Macrame.Internal.Walk (Event (..), What (..), walk)
import Macrame.Internal.Writer (writeExpr)
import Spec.Parse (parseModuleText)
import Spec.Pattern (conS, expr, listOf, lookups, strS, tagRef, varS)
import Spec.Session (Toolchain)
import Spec.Term (baseExtensions, binderSpans, moduleNamed, testModule)
import Spec.Test (Test (..), Verdict (..))

-- Sorts

macroOf :: [Sort] -> Sort -> MacroSort
macroOf ps r = MacroSort {parameters = ps, result = Returns r}

-- | The sorts of the macros the tests define, by name.
sorts :: [(String, MacroSort)]
sorts =
  [ ("swap", macroOf [Sort.Tuple expr expr []] expr),
    ("allOf", macroOf [listOf expr] expr),
    ("double", exprToExpr),
    ("addTwice", exprToExpr),
    ("opt", macroOf [] expr),
    ("check", exprToExpr),
    ("outer", macroOf [] expr),
    ("applyTo", macroOf [expr, Sort.Macro exprToExpr] expr),
    ("lit", exprToExpr),
    ("c", macroOf [] expr),
    ("lam", macroOf [varS] expr),
    ("letIn", macroOf [varS] expr),
    ("inf", macroOf [varS] expr),
    ("isCon", macroOf [conS] expr),
    ("isLit", macroOf [strS] expr),
    ("viaImp", exprToExpr),
    ("counter", MacroSort {parameters = [varS], result = ReturnsDecls}),
    ("f", exprToExpr),
    ("pairUp", exprToExpr),
    ("inc", exprToExpr),
    ("total", exprToExpr),
    ("nilE", macroOf [] expr),
    ("nil", macroOf [] (listOf expr)),
    ("pick", macroOf [] varS),
    ("viaBody", macroOf [] expr)
  ]

exprToExpr :: MacroSort
exprToExpr = macroOf [expr] expr

-- | Macros of another module: never in the table.
imported :: [(String, MacroSort)]
imported = [("imp", exprToExpr)]

macroLookup :: LocatedN RdrName -> Identity MacroLookup
macroLookup n = Identity $ case lookup s sorts of
  Just m -> IsMacro (Entity testModule (mkVarOcc s)) m
  Nothing -> case lookup s imported of
    Just m -> IsMacro (Entity (moduleNamed "Lib") (mkVarOcc s)) m
    Nothing -> MacroNotInScope
  where
    s = occNameString (rdrNameOcc (unLoc n))

-- Setting up

-- | A module, read and checked.
data Setup = Setup
  { env :: ExpandEnv,
    -- | The outermost uses, checked, in order.
    uses :: [Sorted],
    decls :: [LHsDecl GhcPs]
  }

-- | Read and check the clauses and uses of a module, as the plugin
-- does.
setup :: Toolchain -> [String] -> IO (Either String Setup)
setup tc ls = do
  let extensions = baseExtensions ++ ["TemplateHaskellQuotes", "LambdaCase"]
  -- Signatures go last, so the lines of the clauses and uses are the
  -- lines given, from line 2. Their types are not read.
  let signatures = [n ++ " :: Macro" | (n, _) <- sorts]
      text = unlines ("module Test where" : ls ++ signatures)
  parsed <- parseModuleText tc extensions text
  pure $ case parsed of
    Nothing -> Left "does not parse"
    Just m -> do
      let collection = collect m.hsmodDecls
          events = walk m
      bodies <- traverse macroBody [d | Group {status = Checked d} <- collection.groups]
      uses <- traverse (checked collection.decls) (filter isOutermostUse events)
      Right
        Setup
          { env =
              ExpandEnv
                { table = clauseTable testModule bodies,
                  binders = bindingSpans events
                },
            uses,
            decls = collection.decls
          }

-- | What checking needs, with the head variables given.
checkEnv :: Head -> Env Identity
checkEnv h =
  Env
    { lookups,
      macro = macroLookup,
      variables = fmap (.sort) h.variables,
      shown = \_ d -> Shown d
    }

-- | What reading heads needs.
headEnv :: Pattern.Env Identity
headEnv = Pattern.Env {lookups, here = testModule, shown = Shown . ppr}

-- | A macro's heads and bodies, read and checked.
macroBody :: Definition -> Either String MacroBody
macroBody d = do
  let name = occNameString d.name
  srt <- maybe (Left ("no sort for " ++ name)) Right (lookup name sorts)
  hs <- traverse (readOne srt) d.equations
  bs <- traverse (uncurry (body srt)) (zip (toList d.equations) (toList hs))
  case nonEmpty bs of
    Just bs' ->
      Right
        MacroBody
          { heads =
              MacroHeads
                { macro = ReadyMacro {definition = d, sort = srt},
                  heads = hs,
                  coverage = Complete
                },
            bodies = bs'
          }
    Nothing -> Left "no body"
  where
    readOne srt eq =
      case runIdentity (readHead headEnv (zipWith Position srt.parameters eq.patterns)) of
        Signature.Readable h -> Right h
        _ -> Left ("the head of " ++ occNameString d.name ++ " does not read")
    body srt eq h = do
      let vars = fmap (.sort) h.variables
          tags = lookups.tag
      t <- got $ case eq.body of
        ExprBody e -> readBodyExpr tags testModule vars e
        TyBody _ ty -> readBodyType tags testModule vars ty
        DeclsBody at ds -> readBodyDecls tags testModule vars at ds
      let w = case eq.body of
            TyBody _ _ -> AsType
            _ -> AsExpression
      verdict
        (runIdentity (checkBody (checkEnv h) w (mkRdrUnqual d.name) srt.result t))

-- | An outermost use, read and checked.
checked :: [LHsDecl GhcPs] -> Event -> Either String Sorted
checked ds e = do
  t <- got $ case e.what of
    ExprUseEvent u -> readExprUse lookups.tag testModule u
    TypeUseEvent u -> readTypeUse lookups.tag testModule u
    _ -> Identity (Rejected undefinedUse)
  let place = case t.node of
        Use u | AsType <- u.written -> UseInType
        _ | t.at `elem` useLines -> UseAsLine
        _ -> UseInExpression
  verdict (runIdentity (checkUse noVariables place t))
  where
    undefinedUse = error "not a use"
    noVariables =
      Env {lookups, macro = macroLookup, variables = mempty, shown = \_ d -> Shown d}
    useLines =
      [ getLocA x
      | L _ (SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ x)) BareSplice)) <- ds
      ]

got :: Identity (Got a) -> Either String a
got r = case runIdentity r of
  Got x -> Right x
  Rejected ds -> Left ("rejected: " ++ messages ds)

verdict :: Signature.Verdict a -> Either String a
verdict v = case v of
  Signature.Readable x -> Right x
  Signature.Unreadable ds -> Left ("unreadable: " ++ messages ds)
  Signature.Blocked _ -> Left "blocked"

-- Showing

messages :: NonEmpty Diagnostic -> String
messages = intercalate " | " . map oneMessage . toList

oneLine :: (Outputable a) => a -> String
oneLine = showSDocOneLine defaultSDocContext . ppr

-- | A diagnostic on one line, with its chain.
oneMessage :: Diagnostic -> String
oneMessage = unwords . words . showSDocOneLine defaultSDocContext . message

-- | An outcome as text: the result written as an expression.
shownOutcome :: Outcome -> String
shownOutcome o = case o of
  Done t -> maybe ("term " ++ showTerm t) oneLine (writeExpr (erase t))
  Abandoned -> "abandoned"
  Failed d -> "failed: " ++ oneMessage d

showTerm :: Term -> String
showTerm = showSDocOneLine defaultSDocContext . pprTerm

-- Running

expandTest :: String -> IO (Either String ()) -> Test
expandTest n act = Test ("expand: " ++ n) (either FailedWith (const Passed) <$> act)

expect :: Bool -> String -> Either String ()
expect ok why = if ok then Right () else Left why

-- | Expand the last outermost use of a module.
lastUse ::
  Toolchain -> [String] -> (Term -> Outcome -> Either String ()) -> IO (Either String ())
lastUse tc ls k = do
  r <- setup tc ls
  pure $
    r >>= \s -> case reverse s.uses of
      u : _ -> k u.term (expandUse s.env u.term)
      [] -> Left "no use"

-- | The last use expands to this.
gives :: Toolchain -> String -> [String] -> String -> Test
gives tc n ls want = expandTest n $ lastUse tc ls $ \_ o ->
  let g = shownOutcome o in expect (g == want) ("got " ++ g)

-- | The last use expands to a term that prints like this, before
-- erasure.
givesTerm :: Toolchain -> String -> [String] -> String -> Test
givesTerm tc n ls want = expandTest n $ lastUse tc ls $ \_ o -> case o of
  Done t -> expect (showTerm t == want) ("got " ++ showTerm t)
  _ -> Left ("got " ++ shownOutcome o)

-- | An error as 'shownOutcome' shows it: the message, then the chain.
failure :: String -> [String] -> String
failure m fs = unwords (("failed: [Macrame] " ++ m) : map ("in the expansion of " ++) fs)

-- Tests

-- | All expansion tests.
expandTests :: Toolchain -> [Test]
expandTests tc =
  basicTests tc
    ++ metadataTests tc
    ++ nameTests tc
    ++ errorTests tc
    ++ abandonTests tc
    ++ locationTests tc
    ++ normaliseTests

-- Macros used by several tests.
swapM, allOfM, doubleM, addTwiceM, applyToM, totalM, nilEM :: [String]
swapM = ["macro swap (a, b) = (b, a)"]
allOfM = ["macro allOf [] = True", "macro allOf (x : xs) = x && expand allOf xs"]
doubleM = ["macro double x = x * 2"]
addTwiceM = ["macro addTwice x = x + x"]
applyToM = ["macro applyTo x f = expand f x"]
totalM = ["macro total [] = 0", "macro total e = sum e"]
nilEM = ["macro nilE = []"]

basicTests :: Toolchain -> [Test]
basicTests tc =
  [ givesTerm tc "swap" (swapM ++ ["x = expand swap (1, 'c')"]) "('c', 1)",
    gives tc "allOf" (allOfM ++ ["x = expand allOf [p, q]"]) "p && (q && True)",
    gives tc "allOf of nothing" (allOfM ++ ["x = expand allOf []"]) "True",
    gives tc "double" (doubleM ++ ["x = expand double (a + 1)"]) "(a + 1) * 2",
    gives tc "copies" (addTwiceM ++ ["x = expand addTwice (f 1)"]) "(f 1) + (f 1)",
    gives
      tc
      "a macro passed by name"
      (doubleM ++ applyToM ++ ["x = expand applyTo 1 double"])
      "1 * 2",
    gives
      tc
      "a use in an argument is expanded before matching"
      (totalM ++ nilEM ++ ["x = expand total (expand nilE)"])
      "0",
    gives tc "the last clause" (totalM ++ ["x = expand total xs"]) "sum xs",
    gives
      tc
      "a use in code in an argument"
      (doubleM ++ ["macro f x = x", "x = expand f (\\w -> expand double w)"])
      "\\ w -> (w * 2)",
    gives
      tc
      "a chain whose tail becomes a list"
      (allOfM ++ ["macro nil = []", "x = expand allOf (x0 : expand nil)"])
      "x0 && True"
  ]

metadataTests :: Toolchain -> [Test]
metadataTests tc =
  [ givesTerm
      tc
      "metadata stays before erasure"
      (optM ++ ["x = expand opt"])
      "x :@ Optional",
    gives
      tc
      "metadata reaches a macro from an argument"
      (optM ++ checkM ++ ["x = expand check (expand opt)"])
      "True",
    gives
      tc
      "metadata reaches a macro from a body"
      (optM ++ checkM ++ ["macro outer = expand check (expand opt)", "x = expand outer"])
      "True",
    gives tc "no metadata" (checkM ++ ["x = expand check y"]) "False"
  ]
  where
    optM = ["macro opt = x :@ Optional"]
    checkM = ["macro check (_ :@ Optional) = True", "macro check _ = False"]

nameTests :: Toolchain -> [Test]
nameTests tc =
  [ gives tc "a name at a binder" (lamM ++ ["x = expand lam y"]) "\\ y -> y",
    gives
      tc
      "a qualified name at a pattern variable"
      (lamM ++ ["x = expand lam M.y"])
      (failure notAName ["Test.lam, used at Test.hs:3:5"]),
    gives
      tc
      "a qualified name at a binder"
      ["macro letIn v = let v = 1 in v", "x = expand letIn M.y"]
      (failure notAName ["Test.letIn, used at Test.hs:3:5"]),
    gives
      tc
      "a qualified name from a use in an argument"
      (lamM ++ pickM ++ ["x = expand lam (expand pick)"])
      (failure notAName ["Test.lam, used at Test.hs:4:5"]),
    gives
      tc
      "a qualified name from a use in a body"
      ( lamM
          ++ pickM
          ++ ["macro viaBody = expand lam (expand pick)", "x = expand viaBody"]
      )
      ( failure
          notAName
          ["Test.lam, used at Test.hs:4:17", "Test.viaBody, used at Test.hs:5:5"]
      ),
    gives
      tc
      "a qualified name at an operator"
      ["macro inf f = 1 `f` 2", "x = expand inf P.max"]
      "1 `P.max` 2",
    gives
      tc
      "a qualified name at a constructor pattern"
      ["macro isCon C = \\case C -> True; _ -> False", "x = expand isCon M.Nothing"]
      "\\case M.Nothing -> True _ -> False",
    gives
      tc
      "a string at a pattern variable"
      ["macro isLit s = \\case s -> True; _ -> False", "x = expand isLit \"a\""]
      "\\case \"a\" -> True _ -> False"
  ]
  where
    lamM = ["macro lam v = \\v -> v"]
    pickM = ["macro pick = M.y"]
    notAName = "'M.y' is a binder or part of a name expression, so it cannot be qualified"

errorTests :: Toolchain -> [Test]
errorTests tc =
  [ gives
      tc
      "no clause matches"
      (litM ++ ["x = expand lit 2"])
      (failure noClause ["Test.lit, used at Test.hs:3:5"]),
    gives
      tc
      "no clause matches, in a body"
      (litM ++ ["macro c = expand lit 2", "x = expand c"])
      ( failure
          noClause
          ["Test.lit, used at Test.hs:3:11", "Test.c, used at Test.hs:4:5"]
      ),
    gives
      tc
      "no clause matches, in an argument"
      (litM ++ doubleM ++ ["x = expand double (expand lit 2)"])
      (failure noClause ["Test.lit, used at Test.hs:4:20"])
  ]
  where
    litM = ["macro lit 1 = True"]
    noClause = "No clause of 'lit' matches its arguments"

abandonTests :: Toolchain -> [Test]
abandonTests tc =
  [ gives tc "an imported macro" ["x = expand imp 1"] "abandoned",
    gives
      tc
      "an imported macro in an argument"
      (doubleM ++ ["x = expand double (expand imp 1)"])
      "abandoned",
    gives
      tc
      "an imported macro in a body"
      ["macro viaImp x = expand imp x", "x = expand viaImp 1"]
      "abandoned",
    gives
      tc
      -- The scan rejects a quotation as an argument, so the plugin never
      -- gets here: this matters from when declaration macros expand.
      "a declaration macro in a line of an argument"
      ( ["macro counter n = [d| n = 1 |]", "macro f x = x"]
          ++ ["x = expand f [d| expand counter a |]"]
      )
      "abandoned",
    expandTest "a line is left alone" $ do
      r <- setup tc ["macro counter n = [d| n = 1 |]", "expand counter a"]
      pure $
        r >>= \s -> do
          expect (map (.result) s.uses == [ReturnsDecls]) "not a line"
          let w = expandModule s.env s.uses s.decls
          expect (null w.diagnostics) "a diagnostic"
          expect (map oneLine w.decls == map oneLine s.decls) "the declarations changed"
  ]

locationTests :: Toolchain -> [Test]
locationTests tc =
  [ expandTest "the result is at the use, bound terms where they were" $
      lastUse tc ["macro pairUp x = (x, [x, 1])", "x = expand pairUp (f y)"] $ \u o ->
        case (o, u.node) of
          (Done t, Use v) | a : _ <- v.arguments -> do
            let mine = nub (spansOf t)
                theirs = spansOf a
            expect (all (`elem` (u.at : theirs)) mine) ("spans: " ++ positions mine)
            expect (u.at `elem` mine) "nothing at the use"
            expect (all (`elem` mine) theirs) "an argument moved"
          _ -> Left ("got " ++ shownOutcome o),
    expandTest "code is at the use" $
      lastUse tc ["macro inc x = x + 1", "x = expand inc y"] $ \u o -> case o of
        Done t -> case writeExpr (erase t) of
          Just e -> do
            let ls = literalSpans e
            expect (not (null ls) && all (== u.at) ls) ("spans: " ++ positions ls)
          Nothing -> Left "not written"
        _ -> Left ("got " ++ shownOutcome o),
    expandTest "a name keeps its argument's location" $
      lastUse tc ["macro lam v = \\v -> v", "x = expand lam y"] $ \u o ->
        case (o, u.node) of
          (Done t, Use v) | a : _ <- v.arguments -> case writeExpr (erase t) of
            Just e ->
              let bs = binderSpans e
               in expect (bs == [a.at]) ("spans: " ++ positions bs)
            Nothing -> Left "not written"
          _ -> Left ("got " ++ shownOutcome o)
  ]
  where
    positions = show . map position
    position s = case s of
      RealSrcSpan r _ -> show (srcSpanStartLine r, srcSpanStartCol r)
      _ -> "?"

-- | Every location of a term and its parts.
spansOf :: Term -> [SrcSpan]
spansOf t = t.at : concatMap piece t.metadata ++ inNode t.node
  where
    piece p = concatMap spansOf p.fields
    inNode n = case n of
      Ident i -> [i.at]
      List xs -> concatMap spansOf xs
      Tuple a b cs -> concatMap spansOf (a : b : cs)
      Annotated e ty -> spansOf e ++ spansOf ty
      App f xs -> spansOf f ++ concatMap spansOf xs
      TypeForm x -> spansOf x
      ConsChain xs tl -> concatMap spansOf xs ++ spansOf tl
      Node _ xs -> concatMap spansOf xs
      _ -> []

-- | The locations of the literals in some syntax.
literalSpans :: (Data a) => a -> [SrcSpan]
literalSpans x = case cast x of
  Just (e :: LHsExpr GhcPs) | HsOverLit {} <- unLoc e -> [getLocA e]
  _ -> concat (gmapQ literalSpans x)

normaliseTests :: [Test]
normaliseTests =
  [ normalises "a list tail" (chain [x] (plain (List [a]))) "[x, a]",
    normalises "a chain tail" (chain [x] (chain [y] ys)) "x : y : ys",
    normalises "a tail with metadata" (chain [x] (tagged (plain (List [a])))) "[x, a]",
    normalises
      "a chain with metadata"
      (tagged (chain [x] (plain (List [a]))))
      "[x, a] :@ Opt",
    normalises "another tail" (chain [x] ys) "x : ys"
  ]
  where
    normalises n t want =
      Test ("expand: normalise: " ++ n) . pure $
        let g = showTerm (normalise t)
         in if g == want then Passed else FailedWith ("got " ++ g)
    plain n = Term {at = noSrcSpan, metadata = [], node = n}
    name v =
      plain
        ( Ident
            Identifier
              { name = mkRdrUnqual (mkVarOcc v),
                at = noSrcSpan,
                writtenIn = testModule,
                referent = Nothing
              }
        )
    x = name "x"
    y = name "y"
    a = name "a"
    ys = name "ys"
    chain hs tl = case hs of
      h : rest -> plain (ConsChain (h :| rest) tl)
      [] -> tl
    tagged t = t {metadata = [Piece (tagRef "Opt" "Meta") []]}
