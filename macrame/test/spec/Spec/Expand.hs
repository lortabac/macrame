{-# LANGUAGE MonoLocalBinds #-}

-- | Unit tests of expansion. Each test parses a module with macro
-- clauses and uses, reads and checks them with made-up sorts, and
-- expands a use.
module Spec.Expand
  ( -- * Tests
    expandTests,

    -- * Setting up
    Setup (..),
    setup,
    oneMessage,
  )
where

import Data.Data (Data, gmapQ)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List (intercalate, isInfixOf, nub, sort)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Typeable (cast)
import GHC.Data.Strict qualified as Strict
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
    tyClDeclLName,
  )
import GHC.Parser.Annotation (LocatedN, getLocA, locA)
import GHC.Types.Name.Occurrence (OccName, mkDataOcc, mkTcOcc, mkVarOcc, occNameString)
import GHC.Types.Name.Reader (RdrName, mkRdrQual, mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc
  ( BufPos (..),
    BufSpan (..),
    GenLocated (..),
    SrcSpan (..),
    getBufSpan,
    noSrcSpan,
    removeBufSpan,
    srcSpanStartCol,
    srcSpanStartLine,
    unLoc,
  )
import GHC.Unit.Module (mkModuleName)
import GHC.Utils.Outputable (Outputable, defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Bodies (ClauseBody (..), MacroBody (..), clauseTable)
import Macrame.Internal.Check
  ( Env (..),
    MacroLookup (..),
    TypeLookup (..),
    TypeResolution (..),
    TypeVerdict (..),
    UsePlace (..),
    checkBody,
    checkTerm,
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
import Macrame.Internal.Describe (Accepted (..), accepted, readDeclaration)
import Macrame.Internal.Description (Description (..), constrEntity)
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    Expansion (..),
    Frame (..),
    Place (..),
    Reported (..),
    Shown (..),
    UnknownType (..),
    UnknownTypeReason (..),
  )
import Macrame.Internal.Expand
  ( ExpandEnv (..),
    Expanded (..),
    Limits (..),
    Outcome (..),
    Rewritten (..),
    Selectors (..),
    bindingSpans,
    expandModule,
    expandUse,
    generatedType,
    limitsOf,
    normalise,
  )
import Macrame.Internal.Expand qualified as Expand
import Macrame.Internal.Heads (MacroHeads (..))
import Macrame.Internal.Hygiene (TypeArguments (..))
import Macrame.Internal.Names
  ( ClauseNames (..),
    emptyScope,
    readClauseNames,
    scopeVariables,
  )
import Macrame.Internal.Options (defaultOptions)
import Macrame.Internal.Pattern
  ( Head (..),
    Lookups (..),
    Position (..),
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
import Macrame.Internal.References (definedNameOf)
import Macrame.Internal.Report (message)
import Macrame.Internal.Resolve (Resolved (..), Segment (..))
import Macrame.Internal.Scope (Entity (..), Resolution (..), toGlobal)
import Macrame.Internal.Signature (ReadyMacro (..))
import Macrame.Internal.Signature qualified as Signature
import Macrame.Internal.Sort (MacroSort (..), Result (..), Sort)
import Macrame.Internal.Sort qualified as Sort
import Macrame.Internal.Stub (descOfEntity)
import Macrame.Internal.Term
  ( IdentSource (..),
    Identifier (..),
    Meaning (..),
    Node (..),
    Piece (..),
    Sorted (..),
    Term (..),
    Use (..),
    WrittenAs (..),
    erase,
    noSyntaxInside,
    pprTerm,
  )
import Macrame.Internal.Uses (isOutermostUse)
import Macrame.Internal.Walk (Event (..), NameRole (..), What (..), walk)
import Macrame.Internal.Writer (writeDecls, writeExpr, writeType)
import Spec.Parse (parseModuleText)
import Spec.Pattern
  ( conS,
    dataDescS,
    desc,
    expr,
    field,
    listOf,
    lookups,
    strS,
    tagRef,
    tyS,
    varS,
  )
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
    ("wrap", MacroSort {parameters = [varS], result = ReturnsDecls}),
    ("loopD", MacroSort {parameters = [varS], result = ReturnsDecls}),
    ("nothingD", MacroSort {parameters = [], result = ReturnsDecls}),
    ("eqs", MacroSort {parameters = [varS], result = ReturnsDecls}),
    ("f", exprToExpr),
    ("pairUp", exprToExpr),
    ("inc", exprToExpr),
    ("total", exprToExpr),
    ("nilE", macroOf [] expr),
    ("nil", macroOf [] (listOf expr)),
    ("pick", macroOf [] varS),
    ("viaBody", macroOf [] expr),
    ("loop", exprToExpr),
    ("ping", exprToExpr),
    ("pong", exprToExpr),
    ("g", exprToExpr),
    ("h", exprToExpr),
    ("twice", exprToExpr),
    ("pair2", macroOf [expr, expr] expr),
    ("outer2", macroOf [] expr),
    ("twoH", exprToExpr),
    ("drop1", exprToExpr),
    ("pairT", macroOf [tyS] tyS),
    ("withEnv", macroOf [tyS] tyS),
    ("quadT", macroOf [tyS] tyS),
    ("idT", macroOf [tyS] tyS),
    ("annot", macroOf [expr, tyS] expr),
    ("getter", macroOf [varS] varS),
    ("labelled", macroOf [varS] expr),
    ("useGetter", macroOf [varS] expr),
    ("newtypeN", MacroSort {parameters = [varS], result = ReturnsDecls}),
    ("boxedT", macroOf [varS] tyS),
    ("fieldN", MacroSort {parameters = [varS], result = ReturnsDecls}),
    ("classN", MacroSort {parameters = [conS], result = ReturnsDecls}),
    ("matchS", macroOf [varS] expr),
    ("build", macroOf [strS] varS),
    ("unitN", MacroSort {parameters = [conS], result = ReturnsDecls}),
    ("fd", macroOf [dataDescS] tyS),
    ("gd", macroOf [dataDescS] tyS),
    ("areaD", macroOf [desc] tyS),
    ("wrapD", macroOf [conS] tyS),
    ("wrapK", macroOf [conS] dataDescS),
    ("byNameK", macroOf [varS] dataDescS),
    ("idCon", macroOf [conS] conS),
    ("applyK", macroOf [Sort.Macro (macroOf [conS] dataDescS), conS] dataDescS),
    ("colorsK", macroOf [] dataDescS),
    ("spreadArgs", macroOf [listOf expr] expr),
    ("spreadPair", macroOf [listOf expr] expr),
    ("spreadUnit", macroOf [listOf expr] expr),
    ("spreadCode", macroOf [listOf expr] expr),
    ("spreadMeta", macroOf [listOf expr] expr),
    ("spreadUse", macroOf [listOf expr] expr),
    ("spreadTy", macroOf [listOf tyS] tyS),
    ("sumD", MacroSort {parameters = [conS, listOf constrS], result = ReturnsDecls}),
    ("recD", MacroSort {parameters = [conS, listOf field], result = ReturnsDecls}),
    ("copies", macroOf [listOf expr] expr),
    ("flat", macroOf [listOf (listOf expr)] expr),
    ("inner", macroOf [listOf (listOf expr)] expr),
    ("metaL", macroOf [listOf expr] expr),
    ("perLet", MacroSort {parameters = [listOf varS], result = ReturnsDecls}),
    ("prefixL", macroOf [listOf varS] expr),
    ("altL", macroOf [listOf conS] expr),
    ("letL", macroOf [listOf conS] expr),
    ("freshOne", macroOf [listOf expr] expr),
    ("freshEach", macroOf [listOf (listOf expr)] expr),
    ("freshIn", exprToExpr),
    ("readFresh", macroOf [listOf expr] expr),
    ("readThrough", macroOf [listOf expr] expr),
    ("readEach", macroOf [listOf (listOf expr)] expr),
    ("sigL", MacroSort {parameters = [listOf varS], result = ReturnsDecls})
  ]

exprToExpr :: MacroSort
exprToExpr = macroOf [expr] expr

constrS :: Sort
constrS = Sort.Shape constrEntity

-- | Macros of another module: never in the table.
imported :: [(String, MacroSort)]
imported = [("imp", exprToExpr)]

macroLookup :: LocatedN RdrName -> Identity MacroLookup
macroLookup n
  | s == "descOf" = Identity (IsMacro descOfEntity (macroOf [conS] dataDescS))
  | otherwise = Identity $ case lookup s sorts of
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
-- does, with the default limits.
setup :: Toolchain -> [String] -> IO (Either String Setup)
setup tc = setupWith tc defaultLimits

defaultLimits :: Limits
defaultLimits = limitsOf defaultOptions

-- | 'setup' with other limits.
setupWith :: Toolchain -> Limits -> [String] -> IO (Either String Setup)
setupWith tc limits ls = do
  let extensions =
        baseExtensions
          ++ [ "TemplateHaskellQuotes",
               "LambdaCase",
               "NamedFieldPuns",
               "RecordWildCards",
               "PatternSynonyms",
               "ViewPatterns"
             ]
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
      let ds = collection.decls
      bodies <-
        traverse (macroBody ds) [d | Group {status = Checked d} <- collection.groups]
      uses <- traverse (checked ds) (filter isOutermostUse events)
      Right
        Setup
          { env =
              ExpandEnv
                { table = clauseTable testModule (Just text) bodies,
                  here = testModule,
                  binders = bindingSpans events,
                  limits,
                  descriptions = describeAll ds uses,
                  typeName = arriving ds,
                  typeArguments = NoRequiredTypeArguments,
                  selectors = WithSelectors
                },
            uses,
            decls = collection.decls
          }

-- | What checking needs, with the variables and placeholders of a
-- clause.
checkEnv :: [LHsDecl GhcPs] -> ClauseNames -> Env Identity
checkEnv ds cn =
  Env
    { lookups,
      macro = macroLookup,
      typeName = localTypes ds,
      scope = cn.scope,
      here = testModule,
      fallible = \_ -> pure False,
      unused = \_ -> pure (),
      localNames = Set.empty,
      shown = \_ d -> Shown d
    }

-- | What reading heads needs.
headEnv :: Pattern.Env Identity
headEnv = Pattern.Env {lookups, here = testModule, shown = Shown . ppr}

-- | A macro's heads and bodies, read and checked.
macroBody :: [LHsDecl GhcPs] -> Definition -> Either String MacroBody
macroBody decls d = do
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
      cn <-
        either (Left . ("names: " ++) . messages) Right (readClauseNames h.variables eq)
      let vars = scopeVariables cn.scope
          tags = lookups.tag
      t <- got $ case eq.body of
        ExprBody e -> readBodyExpr tags testModule vars e
        TyBody _ ty -> readBodyType tags testModule vars ty
        DeclsBody at ds -> readBodyDecls tags testModule vars at ds
      let w = case eq.body of
            TyBody _ _ -> AsType
            _ -> AsExpression
          macro = mkRdrUnqual d.name
      s <- verdict (runIdentity (checkBody (checkEnv decls cn) w macro srt.result t))
      Right ClauseBody {names = cn.bindings, body = s}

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
  case t.node of
    -- A use of descOf alone, or of a macro that gives a DataDesc, at its
    -- own sort, to see its result.
    Use u
      | givesDesc (occNameString (rdrNameOcc u.macro.name)) ->
          let atSort = checkTerm noVariables AsExpression InTerm dataDescS t
           in Sorted (Returns dataDescS) <$> verdict (runIdentity atSort)
    _ -> verdict (runIdentity (checkUse noVariables place t))
  where
    undefinedUse = error "not a use"
    givesDesc m =
      m == "descOf" || fmap (.result) (lookup m sorts) == Just (Returns dataDescS)
    noVariables =
      Env
        { lookups,
          macro = macroLookup,
          typeName = localTypes ds,
          scope = emptyScope,
          here = testModule,
          fallible = \_ -> pure False,
          unused = \_ -> pure (),
          localNames = Set.empty,
          shown = \_ d -> Shown d
        }
    useLines =
      [ getLocA x
      | L _ (SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ x)) BareSplice)) <- ds
      ]

-- | The data types of a module, for descOf.
localTypes :: [LHsDecl GhcPs] -> LocatedN RdrName -> Identity TypeLookup
localTypes ds n = Identity (TypeNamed (localVerdict ds n))

-- | What a type name names in a module. A few names that are not
-- declared stand for the other errors.
localVerdict :: [LHsDecl GhcPs] -> LocatedN RdrName -> TypeVerdict
localVerdict ds n = case [(l, d) | L l (TyClD _ d) <- ds, nameOf d == o] of
  (l, d) : _ -> case accepted d of
    Right _ -> IsLocalType (Entity testModule o)
    Left f -> TypeUnsupported (locA l) f
  [] -> case occNameString o of
    "Late" -> TypeNotFound DeclaredAfterSplice
    "Amb" -> TypeAmbiguous (other "A") (other "B" :| [])
    "Ext" -> TypeNotLocal (other "Lib")
    _ -> TypeNotFound NotDeclared
  where
    o = mkTcOcc (occNameString (rdrNameOcc (unLoc n)))
    nameOf d = rdrNameOcc (unLoc (tyClDeclLName d))
    other m = Entity (moduleNamed m) o

-- | A type name resolved during expansion, in segment 1.
arriving :: [LHsDecl GhcPs] -> LocatedN RdrName -> TypeResolution
arriving ds n =
  TypeResolution
    { verdict = v,
      resolved =
        MkResolved
          { name = unLoc n,
            at = getLocA n,
            segment = Segment 1,
            found = case v of
              IsLocalType e -> Found e
              TypeNotLocal e -> Found e
              TypeAmbiguous e es -> Ambiguous e es
              _ -> NotInScope,
            fallback = Nothing
          }
    }
  where
    v = localVerdict ds n

-- | The descriptions of the data types of a module, as the plugin reads
-- them.
describeAll :: [LHsDecl GhcPs] -> [Sorted] -> Map.Map OccName Description
describeAll ds uses =
  Map.fromList
    [ (rdrNameOcc (unLoc a.name), describe (runIdentity (reading a)))
    | L _ (TyClD _ d) <- ds,
      Right a <- [accepted d]
    ]
  where
    bySpan = Map.fromList [(r, u.term) | u <- uses, RealSrcSpan r _ <- [u.term.at]]
    reading = readDeclaration lookups.tag testModule bySpan
    describe g = case g of
      Got cs -> Described cs
      Rejected es -> Undescribable es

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
  BadDeclaration d es -> "bad declaration " ++ occNameString d ++ ": " ++ messages es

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
lastUse tc = lastUseWith tc defaultLimits

-- | 'lastUse' with other limits.
lastUseWith ::
  Toolchain ->
  Limits ->
  [String] ->
  (Term -> Outcome -> Either String ()) ->
  IO (Either String ())
lastUseWith tc limits ls k = do
  r <- setupWith tc limits ls
  pure $
    r >>= \s -> case reverse s.uses of
      u : _ -> k u.term (expandUse s.env Set.empty u).outcome
      [] -> Left "no use"

-- | The last use expands to this.
gives :: Toolchain -> String -> [String] -> String -> Test
gives tc = givesWith tc defaultLimits

-- | 'gives' with other limits.
givesWith :: Toolchain -> Limits -> String -> [String] -> String -> Test
givesWith tc limits n ls want = expandTest n $ lastUseWith tc limits ls $ \_ o ->
  let g = shownOutcome o in expect (g == want) ("got " ++ g)

-- | Like 'gives', for a use in a type: the result is written as a type.
givesType :: Toolchain -> String -> [String] -> String -> Test
givesType tc n ls want = expandTest n $ lastUse tc ls $ \_ o -> case o of
  Done t -> case writeType (erase t) of
    Just ty -> expect (oneLine ty == want) ("got " ++ oneLine ty)
    Nothing -> Left "not a type"
  _ -> Left ("got " ++ shownOutcome o)

-- | The last use expands to a term that prints like this, before
-- erasure.
givesTerm :: Toolchain -> String -> [String] -> String -> Test
givesTerm tc n ls want = expandTest n $ lastUse tc ls $ \_ o -> case o of
  Done t -> expect (showTerm t == want) ("got " ++ showTerm t)
  _ -> Left ("got " ++ shownOutcome o)

-- | An error as 'shownOutcome' shows it: the message, then the chain.
failure :: String -> [String] -> String
failure m fs = unwords (("failed: [Macrame] " ++ m) : map ("in the expansion of " ++) fs)

-- | 'failure' with a quoted line: the text, then its position.
failureQuoting :: String -> String -> String -> [String] -> String
failureQuoting m q at fs =
  unwords
    ( ("failed: [Macrame] " ++ m)
        : (q ++ " (" ++ at ++ ")")
        : map ("in the expansion of " ++) fs
    )

-- Tests

-- | The roles the walk gives in loops: the variables of generator
-- patterns and the placeholders of lets are LoopBinds, the names of a
-- signature loop and of an equation loop are Defines at the top, and
-- each, Each and an uppercase loop variable give no event.
loopRoles :: Toolchain -> Test
loopRoles tc = expandTest "roles in loops" $ do
  let text =
        unlines
          [ "module Test where",
            "macro m cs vs = [d|",
            "    each [ g :: Int | v <- vs, let g = v ]",
            "    each f C x | C <- cs, let n = show C = x",
            "  |]",
            "macro k cs = \\case Each C | C <- cs -> 1"
          ]
  let extensions =
        baseExtensions
          ++ ["TemplateHaskellQuotes", "LambdaCase", "NamedFieldPuns", "RecordWildCards"]
  parsed <- parseModuleText tc extensions text
  pure $ case parsed of
    Nothing -> Left "does not parse"
    Just m ->
      let roles =
            [ role r ++ " " ++ occNameString (rdrNameOcc (unLoc n))
            | Event {what = NameEvent r n} <- walk m
            ]
          want =
            [ "binds cs",
              "binds vs",
              "defines g",
              "type Int",
              "loop v",
              "expr vs",
              "loop g",
              "expr v",
              "defines f",
              "binds x",
              "expr cs",
              "loop n",
              "expr show",
              "expr C",
              "expr x",
              "binds cs",
              "expr cs"
            ]
       in expect (roles == want) ("got " ++ show roles)
  where
    role r = case r of
      Defines -> "defines"
      Binds -> "binds"
      LoopBinds -> "loop"
      ExprOccurrence -> "expr"
      TypeOccurrence -> "type"
      _ -> "other"

-- | The walk gives Defines to the names of type-level declarations, but
-- not to the family of an instance, nor to the names in a pattern
-- synonym signature or a standalone kind signature.
typeLevelBinders :: Toolchain -> Test
typeLevelBinders tc = expandTest "binders of type-level declarations" $ do
  let extensions = baseExtensions ++ ["PatternSynonyms", "TypeFamilies", "GADTs"]
      text =
        unlines
          [ "module Test where",
            "data D1 = C1 | C2 Int",
            "newtype N1 = MkN1 Int",
            "type S1 = Int",
            "type family F1 a",
            "data family DF a",
            "class K1 a",
            "data G1 where G1C :: G1",
            "pattern P1 = ()",
            "type instance F1 Int = Bool",
            "pattern P1 :: ()",
            "type K2 :: Type",
            "data K2"
          ]
  parsed <- parseModuleText tc extensions text
  pure $ case parsed of
    Nothing -> Left "does not parse"
    Just m ->
      let defined =
            [ occNameString (rdrNameOcc (unLoc n))
            | Event {what = NameEvent Defines n} <- walk m
            ]
          want =
            ["D1", "C1", "C2", "N1", "MkN1", "S1", "F1", "DF", "K1"]
              ++ ["G1", "G1C", "P1", "K2"]
       in expect (defined == want) ("got " ++ show defined)

-- | All expansion tests.
expandTests :: Toolchain -> [Test]
expandTests tc =
  basicTests tc
    ++ metadataTests tc
    ++ nameTests tc
    ++ builtNameTests tc
    ++ typeTests tc
    ++ errorTests tc
    ++ abandonTests tc
    ++ standInTests tc
    ++ lineTests tc
    ++ locationTests tc
    ++ cycleTests tc
    ++ limitTests tc
    ++ descOfTests tc
    ++ generatedTypeTests
    ++ spreadTests tc
    ++ loopTests tc
    ++ freshTests tc
    ++ normaliseTests
    ++ [typeLevelBinders tc, loopRoles tc]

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

-- | The last use, a line, expands to these declarations.
givesDecls :: Toolchain -> String -> [String] -> [String] -> Test
givesDecls tc n ls want = expandTest n $ lastUse tc ls $ \_ o -> case o of
  Done t -> case map oneLine <$> writeDecls (erase t) of
    Just ds -> expect (ds == want) ("got " ++ show ds)
    Nothing -> Left "not written"
  _ -> Left ("got " ++ shownOutcome o)

builtNameTests :: Toolchain -> [Test]
builtNameTests tc =
  [ gives tc "getter" (getterM ++ ["x = (expand getter size) config"]) "getSize",
    gives
      tc
      "labelled"
      (labelledM ++ ["x = expand labelled userName"])
      "(\"Name\",  userName)",
    givesDecls
      tc
      "an uppercase placeholder in a newtype"
      [ "macro newtypeN n = [d| newtype Name = Name Int |] where Name = capitalize n",
        "expand newtypeN clicks"
      ]
      ["newtype Clicks = Clicks Int"],
    givesType
      tc
      "an uppercase placeholder in a type body"
      [ "macro boxedT n = [t| Name Int |] where Name = capitalize n",
        "x :: expand boxedT box"
      ]
      "Box Int",
    givesDecls
      tc
      "a placeholder at a record field label"
      [ "macro fieldN n = [d| data R = R { f :: Int } |] where f = n ++ \"Field\"",
        "expand fieldN size"
      ]
      ["data R = R {sizeField :: Int}"],
    givesDecls
      tc
      "a placeholder at a class name"
      [ "macro classN T = [d| class HasT a |] where HasT = \"Has\" ++ T",
        "expand classN Box"
      ]
      ["class HasBox a"],
    gives
      tc
      "a string placeholder at a pattern"
      [ "macro matchS f = (\\case k -> True; _ -> False) where k = show f",
        "x = expand matchS name"
      ]
      "\\case \"name\" -> True _ -> False",
    gives
      tc
      "a placeholder passed to a nested use"
      ( getterM
          ++ [ "macro useGetter f = expand getter g where g = f ++ \"Value\"",
               "x = expand useGetter size"
             ]
      )
      "getSizeValue",
    gives
      tc
      "dropPrefix failing"
      (labelledM ++ ["x = expand labelled accountId"])
      ( failureQuoting
          "The name 'accountId' does not start with \"user\""
          "dropPrefix \"user\" field"
          "Test.hs:2:59"
          ["Test.labelled, used at Test.hs:3:5"]
      ),
    gives
      tc
      "a qualified name in a name expression"
      (getterM ++ ["x = expand getter M.size"])
      ( failureQuoting
          "'M.size' is a binder or part of a name expression, so it cannot be qualified"
          "field"
          "Test.hs:2:68"
          ["Test.getter, used at Test.hs:3:5"]
      ),
    gives
      tc
      "a built name that is reserved"
      ["macro build s = p where p = s", "x = expand build \"type\""]
      ( failureQuoting
          "The placeholder 'p' gives \"type\", which is reserved"
          "p = s"
          "Test.hs:2:25"
          ["Test.build, used at Test.hs:3:5"]
      ),
    gives
      tc
      "a qualified name at data N"
      ["macro unitN N = [d| data N = N |]", "expand unitN M.Red"]
      ( failureQuoting
          "'M.Red' is a binder or part of a name expression, so it cannot be qualified"
          "N"
          "Test.hs:2:26"
          ["Test.unitN, used at Test.hs:3:1"]
      )
  ]
  where
    getterM =
      ["macro getter field = getField where getField = \"get\" ++ capitalize field"]
    labelledM =
      [ "macro labelled field = (label, field) where label = "
          ++ "show (dropPrefix \"user\" field)"
      ]

typeTests :: Toolchain -> [Test]
typeTests tc =
  [ givesType tc "a use in a type" (pairM ++ ["x :: expand pairT Int"]) "(Int, Int)",
    givesType
      tc
      "type variables are copied"
      ["macro withEnv t = [t| env -> t |]", "x :: expand withEnv Int"]
      "env -> Int",
    givesType
      tc
      "a use in a type body"
      ( pairM
          ++ [ "macro quadT t = [t| expand pairT (expand pairT t) |]",
               "x :: expand quadT Int"
             ]
      )
      "((Int, Int), (Int, Int))",
    givesType
      tc
      "a literal from a type"
      ["macro idT t = [t| t |]", "x :: Proxy (expand idT \"s\")"]
      "\"s\"",
    gives
      tc
      "the keyword is dropped at a type"
      ["macro annot e t = (e :: t)", "x = expand annot 1 (type (Maybe Int))"]
      "(1 :: Maybe Int)"
  ]
  where
    pairM = ["macro pairT t = [t| (t, t) |]"]

nameTests :: Toolchain -> [Test]
nameTests tc =
  [ gives tc "a name at a binder" (lamM ++ ["x = expand lam y"]) "\\ y -> y",
    gives
      tc
      "a qualified name at a pattern variable"
      (lamM ++ ["x = expand lam M.y"])
      (failureQuoting notAName "v" "Test.hs:2:16" ["Test.lam, used at Test.hs:3:5"]),
    gives
      tc
      "a qualified name at a binder"
      ["macro letIn v = let v = 1 in v", "x = expand letIn M.y"]
      (failureQuoting notAName "v" "Test.hs:2:21" ["Test.letIn, used at Test.hs:3:5"]),
    gives
      tc
      "a qualified name from a use in an argument"
      (lamM ++ pickM ++ ["x = expand lam (expand pick)"])
      (failureQuoting notAName "v" "Test.hs:2:16" ["Test.lam, used at Test.hs:4:5"]),
    gives
      tc
      "a qualified name from a use in a body"
      ( lamM
          ++ pickM
          ++ ["macro viaBody = expand lam (expand pick)", "x = expand viaBody"]
      )
      ( failureQuoting
          notAName
          "v"
          "Test.hs:2:16"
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
      ( failureQuoting
          noClause
          "expand lit 2"
          "Test.hs:3:11"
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

-- | Uses that are not expanded get stand-ins. See Note [Stand-ins] in
-- "Macrame.Internal.Expand".
standInTests :: Toolchain -> [Test]
standInTests tc =
  -- A line in a quotation is dropped too: see the fixture
  -- suspend/stand-in-positions. This harness checks it as an expression.
  [ expandTest "stand-ins: held uses" $ do
      r <- setup tc ["x = expand double 1", "y :: expand pairT Int", "expand counter a"]
      pure $
        r >>= \s -> do
          let held = Set.fromList [p | u <- s.uses, RealSrcSpan p _ <- [u.term.at]]
              w = expandModule s.env [] held s.decls
              shown = map oneLine w.decls
          expect (length s.uses == 3) ("got " ++ show (length s.uses) ++ " uses")
          expect ("x = suspendedMacroUse" `elem` shown) ("got " ++ show shown)
          expect ("y :: SuspendedMacroUse" `elem` shown) ("got " ++ show shown)
          expect (not (any ("expand" `isInfixOf`) shown)) ("got " ++ show shown)
          expect (null w.diagnostics) "a diagnostic"
          expect (length w.standIns == 3) ("got " ++ show (length w.standIns)),
    expandTest "stand-ins: an abandoned use" $ do
      r <- setup tc ["x = expand imp 1"]
      pure $
        r >>= \s -> do
          let w = expandModule s.env s.uses mempty s.decls
              shown = map oneLine w.decls
          expect ("x = suspendedMacroUse" `elem` shown) ("got " ++ show shown)
          expect (length w.standIns == 1) ("got " ++ show (length w.standIns))
  ]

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
      -- gets here. The line is still expanded.
      "a declaration macro in a line of an argument"
      ( ["macro counter n = [d| n = 1 |]", "macro f x = x"]
          ++ ["x = expand f [d| expand counter a |]"]
      )
      "[d| a = 1 |]"
  ]

spreadTests :: Toolchain -> [Test]
spreadTests tc =
  [ gives tc "spread arguments" (argsM ++ ["x = expand spreadArgs [2, 3]"]) "f 1 2 3",
    gives tc "no argument left" (argsM ++ ["x = expand spreadArgs []"]) "f 1",
    givesTerm tc "a pair" (pairM ++ ["x = expand spreadPair [1]"]) "(y, 1)",
    gives tc "one part left" (pairM ++ ["x = expand spreadPair []"]) "y",
    gives tc "no part left" (unitM ++ ["x = expand spreadUnit []"]) "()",
    gives
      tc
      "a spread in code"
      (codeM ++ ["x = expand spreadCode [1, 2]"])
      "\\ _w%1 -> g _w%1 1 2",
    givesTerm
      tc
      "the tuple's metadata goes after the part's"
      (metaM ++ ["x = expand spreadMeta []"])
      "y :@ Opt :@ Optional",
    gives
      tc
      "a use as the operand"
      (nilM ++ [useM, "x = expand spreadUse [1]"])
      "[0, 1]",
    givesType
      tc
      "spread types"
      (tyM ++ ["x :: expand spreadTy [Int, Bool]"])
      "Either Int Bool",
    gives
      tc
      "a qualified constructor"
      (sumM ++ ["expand sumD T [PosCon M.A []]"])
      (failureQuoting (notAName "M.A") "cons" "Test.hs:2:41" [sumAt]),
    gives
      tc
      "a qualified field of a constructor"
      (sumM ++ ["expand sumD T [RecCon A [M.x :: Int]]"])
      (failureQuoting (notAName "M.x") "cons" "Test.hs:2:41" [sumAt]),
    gives
      tc
      "a qualified field"
      (recM ++ ["expand recD T [M.x :: Int]"])
      (failureQuoting (notAName "M.x") "fs" "Test.hs:2:45" [recAt]),
    givesDecls
      tc
      "constructors"
      (sumM ++ ["expand sumD T [PosCon A [Int], RecCon B [b :: Bool]]"])
      ["data T = A Int | B {b :: Bool}"]
  ]
  where
    argsM = ["macro spreadArgs xs = f 1 (spread xs)"]
    pairM = ["macro spreadPair xs = (y, spread xs)"]
    unitM = ["macro spreadUnit xs = (spread xs, spread xs)"]
    codeM = ["macro spreadCode xs = \\w -> g w (spread xs)"]
    metaM = ["macro spreadMeta xs = (y :@ Opt, spread xs) :@ Optional"]
    nilM = ["macro nil = []"]
    useM = "macro spreadUse xs = [0, spread (expand nil), spread xs]"
    tyM = ["macro spreadTy tys = [t| Either (spread tys) |]"]
    sumM = ["macro sumD T cons = [d| data T = Spread cons |]"]
    recM = ["macro recD T fs = [d| data T = T {spread :: fs} |]"]
    sumAt = "Test.sumD, used at Test.hs:3:1"
    recAt = "Test.recD, used at Test.hs:3:1"
    notAName n =
      "'" ++ n ++ "' is a binder or part of a name expression, so it cannot be qualified"

loopTests :: Toolchain -> [Test]
loopTests tc =
  [ gives
      tc
      "copies in order"
      (copiesM ++ ["x = expand copies [1, 2, 3]"])
      "[1 * 2, 2 * 2, 3 * 2]",
    gives tc "an empty list" (copiesM ++ ["x = expand copies []"]) "[]",
    gives tc "a later generator" (flatM ++ ["x = expand flat [[1], [2, 3]]"]) "[1, 2, 3]",
    gives
      tc
      "a loop in each copy"
      (innerM ++ ["x = expand inner [[1], []]"])
      "[[1 + 1], []]",
    givesTerm
      tc
      "the metadata of the list is dropped"
      (metaM ++ ["x = expand metaL [1, 2]"])
      "[1, 2]",
    givesDecls
      tc
      "a let per element, with a where placeholder and an earlier let"
      (perLetM ++ ["expand perLet [a, b]"])
      ["getAOne = 1", "getBOne = 1"],
    gives
      tc
      "an alternative per element"
      (altM ++ ["x = expand altL [A, B]"])
      "\\case A -> 1 B -> 1",
    gives
      tc
      "equations in a let, joined with a fixed one"
      (letM ++ ["x = expand letL [A, B]"])
      "let _f%1 A = 1 _f%1 B = 1 _f%1 _ = 0 in _f%1",
    givesDecls
      tc
      "signatures and equations"
      (sigM ++ ["expand sigL [a, b]"])
      ["a :: Int", "b :: Int", "a = 1", "b = 1"],
    gives
      tc
      "an error of a let, with its chain"
      (prefixM ++ ["x = expand prefixL [getA, setB]"])
      ( failureQuoting
          "The name 'setB' does not start with \"get\""
          "dropPrefix \"get\" v"
          "Test.hs:2:53"
          ["Test.prefixL, used at Test.hs:3:5"]
      )
  ]
  where
    copiesM = ["macro copies xs = each [x * 2 | x <- xs]"]
    flatM = ["macro flat xss = each [x | xs <- xss, x <- xs]"]
    innerM = ["macro inner xss = each [each [x + 1 | x <- xs] | xs <- xss]"]
    metaM = ["macro metaL xs = each [x | x <- xs :@ Opt]", "data Meta = Opt"]
    perLetM =
      [ "macro perLet vs = [d|",
        "    each n | v <- vs, let m = base ++ capitalize v, let n = m ++ \"One\" = 1",
        "  |]",
        "  where base = \"get\""
      ]
    altM = ["macro altL cs = \\case Each C | C <- cs -> 1"]
    letM = ["macro letL cs = let { each f C | C <- cs = 1; f _ = 0 } in f"]
    sigM = ["macro sigL vs = [d| each [v :: Int | v <- vs]; each v | v <- vs = 1 |]"]
    prefixM =
      ["macro prefixL vs = each [n | v <- vs, let n = show (dropPrefix \"get\" v)]"]

-- | Fresh lists. The first ones look at the numbers that the binders of
-- a nested use get after the list, the others read it.
freshTests :: Toolchain -> [Test]
freshTests tc =
  [ gives
      tc
      "a fresh list takes numbers after the binders of the body"
      (freshInM ++ freshOneM ++ ["x = expand freshOne [p, q]"])
      "\\ _a%1 -> (\\ _b%4 -> _b%4 _a%1)",
    gives
      tc
      "a fresh list of nothing takes no number"
      (freshInM ++ freshOneM ++ ["x = expand freshOne []"])
      "\\ _a%1 -> (\\ _b%2 -> _b%2 _a%1)",
    gives
      tc
      "a let is built once per element"
      (freshInM ++ freshEachM ++ ["x = expand freshEach [[p], [q, r]]"])
      "[\\ _a%1 -> (\\ _b%3 -> _b%3 _a%1), \\ _a%1 -> (\\ _b%6 -> _b%6 _a%1)]",
    gives
      tc
      "a generator gives one copy per name of the pattern"
      (readFreshM ++ ["x = expand readFresh [p, q]"])
      "\\ (P _xs%1 _xs%2) -> [g _xs%1, g _xs%2]",
    gives
      tc
      "a fresh name through a macro keeps its name"
      (freshInM ++ readThroughM ++ ["x = expand readThrough [p]"])
      "\\ (P _xs%1) -> [\\ _b%2 -> _b%2 _xs%1]",
    gives
      tc
      "each copy of a loop reads its own list"
      (readEachM ++ ["x = expand readEach [[p], [q, r]]"])
      "[\\ (P _xs%1) -> [_xs%1], \\ (P _xs%2 _xs%3) -> [_xs%2, _xs%3]]"
  ]
  where
    freshInM = ["macro freshIn e = \\b -> b e"]
    freshOneM =
      ["macro freshOne es = \\a -> expand freshIn a", "  where _xs = freshLocals es"]
    freshEachM =
      [ "macro freshEach ess =",
        "  each [\\a -> expand freshIn a | es <- ess, let _xs = freshLocals es]"
      ]
    readFreshM =
      [ "macro readFresh es = \\(P (Spread xs)) -> each [g x | x <- xs]",
        "  where xs = freshLocals es"
      ]
    readThroughM =
      [ "macro readThrough es = \\(P (Spread xs)) -> each [expand freshIn x | x <- xs]",
        "  where xs = freshLocals es"
      ]
    readEachM =
      [ "macro readEach ess =",
        "  each [\\(P (Spread xs)) -> each [x | x <- xs]",
        "       | es <- ess, let xs = freshLocals es]"
      ]

lineTests :: Toolchain -> [Test]
lineTests tc =
  [ expandTest "a line is replaced by its declarations" $ do
      r <- setup tc ["macro counter n = [d| n = 1 |]", "expand counter a"]
      pure $
        r >>= \s -> do
          expect (map (.result) s.uses == [ReturnsDecls]) "not a line"
          let w = expandModule s.env s.uses mempty s.decls
              shown = map oneLine w.decls
          expect (null w.diagnostics) "a diagnostic"
          expect ("a = 1" `elem` shown) ("got " ++ show shown)
          expect (not (any ("expand" `isInfixOf`) shown)) ("got " ++ show shown),
    expandTest "a line in a body is expanded on the chain" $
      lastUse tc (counterM ++ [wrapM, "expand wrap a"]) $ \_ o -> case o of
        Done t -> case map oneLine <$> writeDecls (erase t) of
          Just ds -> expect (ds == ["a = 1"]) ("got " ++ show ds)
          Nothing -> Left "not written"
        _ -> Left ("got " ++ shownOutcome o),
    expandTest "equations written in a body count as generated" $
      lastUse tc (nothingM ++ [eqsM, "expand eqs g"]) $ \_ o -> case o of
        Done t -> case writeDecls (erase t) of
          Just ds -> expect (length ds == 1) ("got " ++ show (map oneLine ds))
          Nothing -> Left "not written"
        _ -> Left ("got " ++ shownOutcome o),
    gives
      tc
      "a cycle through a line"
      ["macro loopD n = [d| expand loopD n |]", "expand loopD a"]
      ( failureQuoting
          ("'loopD' is used again with the same arguments while it is being expanded")
          "expand loopD n"
          "Test.hs:2:21"
          ["Test.loopD, used at Test.hs:2:21", "Test.loopD, used at Test.hs:3:1"]
      )
  ]
  where
    counterM = ["macro counter n = [d| n = 1 |]"]
    wrapM = "macro wrap n = [d| expand counter n |]"
    nothingM = ["macro nothingD = [d| |]"]
    eqsM = "macro eqs f = [d| f 0 = 1; expand nothingD; f n = n |]"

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
            expect
              (not (null ls) && all (== removeBufSpan u.at) ls)
              ("spans: " ++ positions ls)
          Nothing -> Left "not written"
        _ -> Left ("got " ++ shownOutcome o),
    offsetsHold "a name of this module keeps its offsets" id $
      -- The r is renamed, and the (+) is a name alone.
      ["(+)", "+", "negate", "r", "size", "y"],
    offsetsHold
      "a name of another module has those of the use"
      (\env -> env {Expand.here = moduleNamed "Other"})
      ["expand inc y", "y"],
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
    -- What the source has at the offsets in the result, each once.
    offsetsHold n change want = expandTest n $ do
      let ls = ["macro inc x = \\r -> (negate x + 1, r {size}, (+))", "x = expand inc y"]
          text = unlines ("module Test where" : ls)
          at (BufSpan (BufPos a) (BufPos b)) = take (b - a) (drop a text)
      r <- setup tc ls
      pure $ do
        s <- r
        case s.uses of
          [u] | Done t <- (expandUse (change s.env) Set.empty u).outcome ->
            case writeExpr (erase t) of
              Just e ->
                let offsets = [b | Strict.Just b <- map getBufSpan (allSpans e)]
                    found = nub (sort (map at offsets))
                 in expect (found == want) ("got " ++ show found)
              Nothing -> Left "not written"
          _ -> Left "not expanded"
    positions = show . map position
    position s = case s of
      RealSrcSpan r _ -> show (srcSpanStartLine r, srcSpanStartCol r)
      _ -> "?"

cycleTests :: Toolchain -> [Test]
cycleTests tc =
  [ gives
      tc
      "a cycle"
      ["macro loop x = expand loop x", "x = expand loop 1"]
      ( failureQuoting
          (again "loop")
          "expand loop x"
          "Test.hs:2:16"
          ["Test.loop, used at Test.hs:2:16", "Test.loop, used at Test.hs:3:5"]
      ),
    gives
      tc
      "a cycle through another macro"
      [ "macro ping x = expand pong x",
        "macro pong x = expand ping x",
        "x = expand ping 1"
      ]
      ( failureQuoting
          (again "ping")
          "expand ping x"
          "Test.hs:3:16"
          [ "Test.ping, used at Test.hs:3:16",
            "Test.pong, used at Test.hs:2:16",
            "Test.ping, used at Test.hs:4:5"
          ]
      ),
    gives
      tc
      "a cycle through an argument of a use in a body"
      ["macro f x = expand g (expand f x)", "macro g x = x", "x = expand f 1"]
      ( failureQuoting
          (again "f")
          "expand f x"
          "Test.hs:2:23"
          ["Test.f, used at Test.hs:2:23", "Test.f, used at Test.hs:4:5"]
      ),
    gives
      tc
      "other arguments are not a cycle"
      (allOfM ++ ["x = expand allOf [p, p, p]"])
      "p && (p && (p && True))",
    gives
      tc
      "uses side by side are not a cycle"
      (hM ++ ["macro twice x = expand h x + expand h x", "x = expand twice 1"])
      "(1 * 2) + (1 * 2)",
    gives
      tc
      "the same use in two arguments is not a cycle"
      (hM ++ pair2M ++ ["x = expand pair2 (expand h 1) (expand h 1)"])
      "(1 * 2,  1 * 2)"
  ]
  where
    again m =
      "'" ++ m ++ "' is used again with the same arguments while it is being expanded"

limitTests :: Toolchain -> [Test]
limitTests tc =
  [ givesWith
      tc
      (depth 3)
      "as deep as the limit"
      (allOfM ++ ["x = expand allOf [a, b]"])
      "a && (b && True)",
    givesWith
      tc
      (depth 3)
      "deeper than the limit"
      (allOfM ++ ["x = expand allOf [a, b, c]"])
      ( failureQuoting
          (tooDeep 3)
          "expand allOf xs"
          "Test.hs:3:29"
          [ "Test.allOf, used at Test.hs:3:29",
            "Test.allOf, used at Test.hs:3:29",
            "Test.allOf, used at Test.hs:3:29",
            "Test.allOf, used at Test.hs:4:5"
          ]
      ),
    givesWith
      tc
      (depth 2)
      "uses in an argument of a use in a body add no depth"
      (hM ++ ["macro outer2 = expand h (expand h (expand h 1))", "x = expand outer2"])
      "((1 * 2) * 2) * 2",
    givesWith
      tc
      (expansions 2)
      "uses in arguments count"
      (doubleM ++ ["x = expand double (expand double (expand double 1))"])
      (failure (tooMany "double" 2) ["Test.double, used at Test.hs:3:5"]),
    givesWith
      tc
      (expansions 2)
      "the count trips in an argument"
      (doubleM ++ hM ++ twoHM ++ ["x = expand double (expand twoH 1)"])
      ( failureQuoting
          (tooMany "double" 2)
          "expand h (expand h x)"
          "Test.hs:4:16"
          ["Test.h, used at Test.hs:4:16", "Test.twoH, used at Test.hs:5:20"]
      ),
    expandTest "each outermost use has its own count" $ do
      r <-
        setupWith
          tc
          (expansions 2)
          ( doubleM
              ++ [ "y = expand double (expand double 1)",
                   "x = expand double (expand double 2)"
                 ]
          )
      pure $
        r >>= \s ->
          let w = expandModule s.env s.uses mempty s.decls
           in expect (null w.diagnostics) ("got " ++ messages' w.diagnostics),
    givesWith
      tc
      (nodes 5)
      "an argument with too many nodes"
      (["macro drop1 _ = 1"] ++ ["x = expand drop1 (a + b + c)"])
      (failure (tooBig "drop1" 5) ["Test.drop1, used at Test.hs:3:5"]),
    givesWith
      tc
      (nodes 5)
      "a result with too many nodes"
      (doubleM ++ ["x = expand double y"])
      (failure (tooBig "double" 5) ["Test.double, used at Test.hs:3:5"]),
    givesWith
      tc
      (nodes 5)
      "the outermost macro is named"
      (["macro drop1 _ = 1"] ++ doubleM ++ ["x = expand drop1 (expand double y)"])
      (failure (tooBig "drop1" 5) ["Test.double, used at Test.hs:4:19"]),
    -- The argument y has size 2, the result 1 size 1.
    givesWith
      tc
      (nodes 2)
      "a term as big as the limit"
      ["macro drop1 _ = 1", "x = expand drop1 y"]
      "1",
    givesWith
      tc
      (nodes 1)
      "a term one over the limit"
      ["macro drop1 _ = 1", "x = expand drop1 y"]
      (failure (tooBig "drop1" 1) ["Test.drop1, used at Test.hs:3:5"]),
    givesWith
      tc
      (nodes 5)
      "a result with too many nodes, in a body"
      (doubleM ++ ["macro outer = expand double y", "x = expand outer"])
      ( failureQuoting
          (tooBig "outer" 5)
          "expand double y"
          "Test.hs:3:15"
          ["Test.double, used at Test.hs:3:15", "Test.outer, used at Test.hs:4:5"]
      ),
    -- c counts one, lit one more, before its match fails.
    givesWith
      tc
      (expansions 1)
      "a failed match counts"
      (litM ++ ["macro c = expand lit 2", "x = expand c"])
      ( failureQuoting
          (tooMany "c" 1)
          "expand lit 2"
          "Test.hs:3:11"
          ["Test.lit, used at Test.hs:3:11", "Test.c, used at Test.hs:4:5"]
      ),
    givesWith
      tc
      (expansions 2)
      "a failed match within the count"
      (litM ++ ["macro c = expand lit 2", "x = expand c"])
      ( failureQuoting
          "No clause of 'lit' matches its arguments"
          "expand lit 2"
          "Test.hs:3:11"
          ["Test.lit, used at Test.hs:3:11", "Test.c, used at Test.hs:4:5"]
      ),
    expandTest "two errors in one use give one diagnostic" $ do
      r <- setup tc (litM ++ pair2M ++ ["x = expand pair2 (expand lit 2) (expand lit 3)"])
      pure $
        r >>= \s -> case (expandModule s.env s.uses mempty s.decls).diagnostics of
          [d] ->
            let g = oneMessage d
                want =
                  "[Macrame] No clause of 'lit' matches its arguments "
                    ++ "in the expansion of Test.lit, used at Test.hs:4:19"
             in expect (g == want) ("got " ++ g)
          ds -> Left ("got " ++ messages' ds)
  ]
  where
    depth n = defaultLimits {depth = n}
    expansions n = defaultLimits {expansions = n}
    nodes n = defaultLimits {nodes = n}
    hint o = "; the limit is set with -fplugin-opt=Macrame:" ++ o ++ "=<n>"
    tooDeep :: Int -> String
    tooDeep n =
      "Expansions are nested more than " ++ show n ++ " deep" ++ hint "max-depth"
    tooMany :: String -> Int -> String
    tooMany m n =
      "Expanding '"
        ++ m
        ++ "' takes more than "
        ++ show n
        ++ " expansions"
        ++ hint "max-expansions"
    tooBig :: String -> Int -> String
    tooBig m n =
      "Expanding '"
        ++ m
        ++ "' handles a term of more than "
        ++ show n
        ++ " syntax nodes"
        ++ hint "max-nodes"
    twoHM = ["macro twoH x = expand h (expand h x)"]
    litM = ["macro lit 1 = True"]
    messages' = intercalate " | " . map oneMessage

hM, pair2M :: [String]
hM = ["macro h x = x * 2"]
pair2M = ["macro pair2 a b = (a, b)"]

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

-- | Every location in some syntax.
allSpans :: (Data a) => a -> [SrcSpan]
allSpans x = case cast x of
  Just s -> [s]
  Nothing
    | noSyntaxInside x -> []
    | otherwise -> concat (gmapQ allSpans x)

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
                referent = Nothing,
                from = FromClause,
                meaning = NotLookedUp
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

-- descOf

-- | Uses of descOf, as the plugin expands them.
descOfTests :: Toolchain -> [Test]
descOfTests tc =
  [ givesTerm
      tc
      "descOf: a sum"
      ["data Color = Red | Green | Blue", "x = expand descOf Color"]
      "DataDesc Color [PosCon Red [], PosCon Green [], PosCon Blue []]",
    givesTerm
      tc
      "descOf: records and fields declared together"
      [shapeD, "x = expand descOf Shape"]
      "DataDesc Shape [PosCon Circle [Double], RecCon Rect [(width :: Double), (height :: Double)]]",
    givesTerm
      tc
      "descOf: the argument as written, with its metadata"
      ["data Color = Red", "x = expand descOf (M.Color :@ Opt)"]
      "DataDesc (M.Color :@ Opt) [PosCon Red []]",
    expandTest "descOf: every part is at the type name" $
      lastUse tc [shapeD, "x = expand descOf Shape"] $
        \t o -> case (t.node, o) of
          (Use u, Done r)
            | [a] <- u.arguments ->
                let bad = filter (/= spanText a.at) (map spanText (spans r))
                 in expect (null bad) ("other spans: " ++ show (nub bad))
          _ -> Left ("got " ++ shownOutcome o),
    expandTest "descOf: a field use is expanded for each reader" $ do
      r <-
        setup
          tc
          [ fdM,
            "macro pairT t = [t| (t, t) |]",
            "data T = T (expand pairT Int)",
            "y1 :: expand fd (expand descOf T)",
            "y2 :: expand fd (expand descOf T)"
          ]
      pure $
        r >>= \s ->
          let w = expandModule s.env s.uses mempty s.decls
              shown = map oneLine w.decls
           in do
                let errors = unwords (map oneMessage w.diagnostics)
                expect (null w.diagnostics) ("got " ++ errors)
                expect ("data T = T ((Int, Int))" `elem` shown) ("got " ++ show shown)
                expect ("y1 :: (Int, Int)" `elem` shown) ("got " ++ show shown)
                expect ("y2 :: (Int, Int)" `elem` shown) ("got " ++ show shown),
    moduleGives
      tc
      "descOf: the cycle is reported once, at the field"
      [ "macro gd _ = [t| Int |]",
        "data T = T (expand gd (expand descOf T))",
        "y :: expand gd (expand descOf T)"
      ]
      [ failureLine
          "'descOf' is used again with the same arguments while it is being expanded"
          ["Macrame.descOf, used at Test.hs:3:24", "Macrame.descOf, used at Test.hs:3:24"]
      ],
    moduleGives
      tc
      "descOf: a field use that fails is reported once"
      [ "macro areaD (Record _ _) = [t| Int |]",
        "data T = T (expand areaD (Sum A []))",
        "y :: expand gd (expand descOf T)",
        "macro gd _ = [t| Int |]"
      ]
      [ failureLine
          "No clause of 'areaD' matches its arguments"
          ["Test.areaD, used at Test.hs:3:13"]
      ],
    moduleGivesWith
      tc
      (expansionsUpTo 1)
      "descOf: a limit hit in a reading use is that use's"
      [ fdM,
        "macro pairT t = [t| (t, t) |]",
        "data T = T (expand pairT Int)",
        "y :: expand fd (expand descOf T)"
      ]
      [ failureLine
          (tooMany "fd")
          ["Test.pairT, used at Test.hs:4:13", "Macrame.descOf, used at Test.hs:5:17"]
      ],
    moduleGivesWith
      tc
      (expansionsUpTo 1)
      "descOf: one expansion"
      [gdM, "data Color = Red", "y :: expand gd (expand descOf Color)"]
      [ failureLine
          (tooMany "gd")
          ["Test.gd, used at Test.hs:4:6"]
      ],
    moduleGives
      tc
      "descOf: a field type that does not read, reported once"
      [ "macro gd _ = [t| Int |]",
        "data T = T (Int :@ Nope)",
        "y1 :: expand gd (expand descOf T)",
        "y2 :: expand gd (expand descOf T)"
      ]
      ["[Macrame] The tag 'Nope' is not a data constructor in scope"],
    givesTerm
      tc
      "descOf: a name from a head variable"
      [wrapM, "data Color = Red | Green", "x = expand wrapK Color"]
      "DataDesc Color [PosCon Red [], PosCon Green []]",
    expandTest "descOf: a name from a head variable is compared with GHC" $ do
      r <- setup tc [wrapM, "data Color = Red | Green", "x = expand wrapK Color"]
      pure $
        r >>= \s ->
          let w = expandModule s.env s.uses mempty s.decls
              shown = [(oneLine n.name, spanText n.at) | n <- w.resolved]
           in expect (shown == [("Color", "Test.hs:4:18-22")]) ("got " ++ show shown),
    givesTerm
      tc
      "descOf: a built name"
      [ "macro byNameK x = expand descOf T",
        "  where T = capitalize x",
        "data Color = Red | Green",
        "x = expand byNameK color"
      ]
      "DataDesc Color [PosCon Red [], PosCon Green []]",
    givesTerm
      tc
      "descOf: the result of a use"
      [ "macro idCon c = c",
        "data Color = Red | Green",
        "x = expand descOf (expand idCon Color)"
      ]
      "DataDesc Color [PosCon Red [], PosCon Green []]",
    givesTerm
      tc
      "descOf: passed by name"
      [ "macro applyK f x = expand f x",
        "data Color = Red | Green",
        "x = expand applyK descOf Color"
      ]
      "DataDesc Color [PosCon Red [], PosCon Green []]",
    givesTerm
      tc
      "descOf: a clause name through a variable"
      [ wrapM,
        "macro colorsK = expand wrapK Color",
        "data Color = Red | Green",
        "x = expand colorsK"
      ]
      "DataDesc Color [PosCon Red [], PosCon Green []]",
    gives
      tc
      "descOf: through a variable, not declared"
      [wrapM, "x = expand wrapK Missing"]
      (throughWrap notDeclared "Test.hs:3:5"),
    gives
      tc
      "descOf: through a variable, after a splice"
      [wrapM, "x = expand wrapK Late"]
      ( throughWrap
          ( "'Late' is not a type in scope here A name written before a Template "
              ++ "Haskell splice cannot see 'Late', which is declared after it."
          )
          "Test.hs:3:5"
      ),
    gives
      tc
      "descOf: through a variable, ambiguous"
      [wrapM, "x = expand wrapK Amb"]
      ( throughWrap
          "The type name 'Amb' is ambiguous: it could be A.Amb or B.Amb"
          "Test.hs:3:5"
      ),
    gives
      tc
      "descOf: through a variable, imported"
      [wrapM, "x = expand wrapK Ext"]
      ( throughWrap
          ( "'Ext' refers to Lib.Ext, declared in another module; "
              ++ "'descOf' can only describe a data type declared in this module"
          )
          "Test.hs:3:5"
      ),
    gives
      tc
      "descOf: through a variable, unsupported"
      [wrapM, "data Param a = Param a", "x = expand wrapK Param"]
      ( throughWrap
          ( "'descOf' cannot describe 'Param': it has type parameters "
              ++ "Test.hs:3:1: the declaration of 'Param'"
          )
          "Test.hs:4:5"
      ),
    expandTest "descOf: a name written elsewhere is not looked up" $
      elsewhere tc Nothing,
    expandTest "descOf: a name written elsewhere, with a referent" $
      elsewhere tc (Just (Entity testModule (mkTcOcc "Color"))),
    expandTest "descOf: a referent that is not a type is resolved again" $ do
      let dataCon i = i {referent = Just (Entity testModule (mkDataOcc "Color"))}
      o <- changedArgument tc dataCon id
      pure $
        o >>= \x ->
          let g = shownOutcome x
              want = "term DataDesc Color [PosCon Red [], PosCon Green []]"
           in expect (g == want) ("got " ++ g),
    givesTerm
      tc
      "descOf: a name from a head variable, with metadata"
      [wrapM, "data Color = Red", "x = expand wrapK (Color :@ Opt)"]
      "DataDesc (Color :@ Opt) [PosCon Red []]",
    moduleGives
      tc
      "descOf: through a variable, a field use that fails is reported once"
      [ "macro areaD (Record _ _) = [t| Int |]",
        "data T = T (expand areaD (Sum A []))",
        "y :: expand wrapD T",
        "macro wrapD T = [t| expand gd (expand descOf T) |]",
        gdM
      ]
      [ failureLine
          "No clause of 'areaD' matches its arguments"
          ["Test.areaD, used at Test.hs:3:13"]
      ],
    moduleGives
      tc
      "descOf: through a variable, a field type that does not read, reported once"
      [ gdM,
        "macro wrapD T = [t| expand gd (expand descOf T) |]",
        "data T = T (Int :@ Nope)",
        "y1 :: expand wrapD T",
        "y2 :: expand wrapD T"
      ]
      ["[Macrame] The tag 'Nope' is not a data constructor in scope"],
    moduleGivesWith
      tc
      defaultLimits {depth = 1}
      "descOf: the type name before the limits"
      [ gdM,
        "macro wrapD T = [t| expand gd (expand descOf T) |]",
        "y :: expand wrapD Missing"
      ]
      [ failureLineQuoting
          notDeclared
          "expand descOf T (Test.hs:3:32)"
          ["Macrame.descOf, used at Test.hs:3:32", "Test.wrapD, used at Test.hs:4:6"]
      ],
    moduleGives
      tc
      "descOf: a cycle through a variable, reported once"
      [ gdM,
        "macro wrapD T = [t| expand gd (expand descOf T) |]",
        "data T = T (expand wrapD T)",
        "y :: expand gd (expand descOf T)"
      ]
      [ failureLine
          "'wrapD' is used again with the same arguments while it is being expanded"
          [ "Test.wrapD, used at Test.hs:4:13",
            "Macrame.descOf, used at Test.hs:3:32",
            "Test.wrapD, used at Test.hs:4:13"
          ]
      ]
  ]
  where
    wrapM = "macro wrapK T = expand descOf T"
    notDeclared =
      "'Missing' is not a type in scope; "
        ++ "'descOf' needs the name of a data type declared in this module"
    throughWrap m at =
      failureQuoting
        m
        "expand descOf T"
        "Test.hs:2:17"
        ["Macrame.descOf, used at Test.hs:2:17", "Test.wrapK, used at " ++ at]
    failureLineQuoting m q fs =
      unwords (("[Macrame] " ++ m) : q : map ("in the expansion of " ++) fs)
    fdM = "macro fd (DataDesc _ (PosCon _ (t : _) : _)) = [t| t |]"
    gdM = "macro gd _ = [t| Int |]"
    shapeD = "data Shape = Circle Double | Rect { width, height :: Double }"
    tooMany m =
      "Expanding '"
        ++ m
        ++ "' takes more than 1 expansions; the limit is set with "
        ++ "-fplugin-opt=Macrame:max-expansions=<n>"
    expansionsUpTo n = defaultLimits {expansions = n}
    failureLine m fs = unwords (("[Macrame] " ++ m) : map ("in the expansion of " ++) fs)

-- | Expand @expand wrapK Color@ with its argument and the environment
-- changed.
changedArgument ::
  Toolchain ->
  (Identifier -> Identifier) ->
  (ExpandEnv -> ExpandEnv) ->
  IO (Either String Outcome)
changedArgument tc f g = do
  r <-
    setup
      tc
      [ "macro wrapK T = expand descOf T",
        "data Color = Red | Green",
        "x = expand wrapK Color"
      ]
  pure $
    r >>= \s -> case reverse s.uses of
      u : _
        | Use use <- u.term.node,
          [a] <- use.arguments,
          Ident i <- a.node -> do
            let a' = a {node = Ident (f i)}
                t = u.term {node = Use use {arguments = [a']}}
            Right (expandUse (g s.env) Set.empty u {term = t}).outcome
      _ -> Left "no use"

-- | A name written in Lib reaches descOf: it is never looked up, so
-- 'typeName' must not be called.
elsewhere :: Toolchain -> Maybe Entity -> IO (Either String ())
elsewhere tc ref = do
  let fromLib i = i {writtenIn = moduleNamed "Lib", referent = ref}
      noLookup :: ExpandEnv -> ExpandEnv
      noLookup e =
        ExpandEnv
          { table = e.table,
            here = e.here,
            binders = e.binders,
            limits = e.limits,
            descriptions = e.descriptions,
            typeName = \_ -> error "looked up",
            typeArguments = e.typeArguments,
            selectors = e.selectors
          }
  o <- changedArgument tc fromLib noLookup
  pure $
    o >>= \x ->
      let g = shownOutcome x
          want =
            unwords
              [ "failed: [Macrame] 'Color' is written in module Lib, so it cannot name",
                "a type of this module; 'descOf' can only describe a data type declared",
                "in this module expand descOf T (Test.hs:2:17) in the expansion of",
                "Macrame.descOf, used at Test.hs:2:17 in the expansion of Test.wrapK,",
                "used at Test.hs:4:5"
              ]
       in expect (g == want) ("got " ++ g)

-- | The diagnostics of expanding a whole module, each on one line.
moduleGives :: Toolchain -> String -> [String] -> [String] -> Test
moduleGives tc = moduleGivesWith tc defaultLimits

-- | 'moduleGives' with other limits.
moduleGivesWith :: Toolchain -> Limits -> String -> [String] -> [String] -> Test
moduleGivesWith tc limits n ls want = expandTest n $ do
  r <- setupWith tc limits ls
  pure $
    r >>= \s ->
      let found = map oneMessage (expandModule s.env s.uses mempty s.decls).diagnostics
       in expect (found == want) ("got " ++ show found)

-- | Every span in a term: its own and its identifiers'. Tags are left
-- out: they never reach code.
spans :: Term -> [SrcSpan]
spans t = t.at : concatMap piece t.metadata ++ inNode t.node
  where
    piece p = concatMap spans p.fields
    inNode n = case n of
      Ident i -> [i.at]
      List xs -> concatMap spans xs
      Tuple a b cs -> concatMap spans (a : b : cs)
      Annotated e ty -> spans e ++ spans ty
      App f xs -> spans f ++ concatMap spans (toList xs)
      Node _ xs -> concatMap spans xs
      _ -> []

-- | A span as text, to compare.
spanText :: SrcSpan -> String
spanText = oneLine

-- * Generated types

-- | Refining UnknownType for a type a use generates.
generatedTypeTests :: [Test]
generatedTypeTests =
  [ refines "at the name" (unknown (AtName at) gen NotDeclared) True,
    refines "during expansion" (unknown (InExpansion expansion) gen NotDeclared) True,
    refines "not after a splice" (unknown (AtName at) gen DeclaredAfterSplice) False,
    refines "not a type no use generates" (notDeclared (tcName "Other")) False,
    refines "not another module's name" (notDeclared (qualTc "Other" "Gen")) False,
    refines "this module's name" (notDeclared (qualTc "Test" "Gen")) True
  ]
  where
    at = noSrcSpan
    gen = tcName "Gen"
    tcName s = mkRdrUnqual (mkTcOcc s)
    qualTc m s = mkRdrQual (mkModuleName m) (mkTcOcc s)
    expansion =
      Expansion
        { line = Nothing,
          inner = [],
          use = Frame {macro = toGlobal descOfEntity, at}
        }
    unknown reported name reason = UnknownType MkUnknownType {reported, name, reason}
    notDeclared n = unknown (AtName at) n NotDeclared
    generated = Map.singleton (definedNameOf (mkTcOcc "Gen")) noSrcSpan
    refines n d want = Test ("expand: generated type: " ++ n) . pure $
      case generatedType (mkModuleName "Test") generated d of
        UnknownType p -> case (p.reason, want) of
          (GeneratedByMacro _, True) -> Passed
          (GeneratedByMacro _, False) -> FailedWith "refined"
          (_, True) -> FailedWith "not refined"
          (_, False) -> Passed
        _ -> FailedWith "not an UnknownType"
