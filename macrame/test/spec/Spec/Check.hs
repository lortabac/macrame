-- | Unit tests of checking terms against sorts. Each test parses a
-- body with GHC's parser, reads it with some head variables, and checks
-- it with made-up macros, tags and shapes.
module Spec.Check
  ( -- * Tests
    checkTests,

    -- * Helpers
    Vars,
    Kind (..),
    Source (..),
    ex,
    ds,
    readText,
    readTextIn,
    checkedText,
    checkedTextIn,
  )
where

import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List (intercalate, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC.Data.FastString (LexicalFastString (..), fsLit)
import GHC.Parser.Annotation (LocatedN, noLocA)
import GHC.Types.Name.Occurrence
  ( isDataOcc,
    isVarOcc,
    mkTcOcc,
    mkTyVarOcc,
    mkVarOcc,
    occNameString,
  )
import GHC.Types.Name.Reader (RdrName (..), mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc
  ( SrcSpan (..),
    mkSrcLoc,
    mkSrcSpan,
    noSrcSpan,
    srcSpanStartCol,
    unLoc,
  )
import GHC.Unit.Module (moduleName, moduleNameString)
import GHC.Utils.Outputable (defaultSDocContext, showSDocOneLine, text)
import Macrame.Internal.Check
  ( Env (..),
    MacroLookup (..),
    TypeLookup (..),
    TypeVerdict (..),
    UsePlace (..),
    checkBody,
    checkTerm,
    checkUse,
    typeVerdict,
  )
import Macrame.Internal.Clause (Body (..), snippet, wholeBodyQuotation)
import Macrame.Internal.Coverage (canFail)
import Macrame.Internal.Diagnostic
  ( Argument (..),
    Diagnostic,
    ParameterKind (..),
    Place (..),
    Reported (..),
    Shown (..),
    UnknownTypeReason (..),
    UnsupportedFeature (..),
    location,
  )
import Macrame.Internal.Hygiene (TypeArguments (..), locallyBound, scopingOf)
import Macrame.Internal.Names (Placeholder (..), Scope (..), ScopeVariable (..))
import Macrame.Internal.Pattern (Lookups (..))
import Macrame.Internal.Pattern qualified as Pattern
import Macrame.Internal.Reader (Got (..), readBodyDecls, readBodyExpr, readBodyType)
import Macrame.Internal.Report (message)
import Macrame.Internal.Scope (Entity (..), asValue)
import Macrame.Internal.Signature (BlockReason (..), Blocker (..))
import Macrame.Internal.Signature qualified as Signature
import Macrame.Internal.Sort
  ( MacroSort (..),
    Result (..),
    Sort (..),
    SortVariable (..),
    freshListSort,
    freshNameSort,
  )
import Macrame.Internal.Stub (descOfEntity)
import Macrame.Internal.Term
  ( Identifier (..),
    Node (Ident, Use),
    Sorted (..),
    Term (..),
    Use (..),
    WrittenAs (..),
    pprTerm,
  )
import Spec.Body (firstRhs)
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
    tyS,
    varS,
  )
import Spec.Session (Toolchain)
import Spec.Term (baseExtensions, moduleNamed, tags, testModule)
import Spec.Test (Test (..), Verdict (..))

-- Sorts

macroOf :: [Sort] -> Sort -> MacroSort
macroOf ps r = MacroSort {parameters = ps, result = Returns r}

pairS :: Sort
pairS = Tuple expr expr []

sortA, sortB, sortC, sortD :: Sort
sortA = variable "a"
sortB = variable "b"
sortC = variable "c"
sortD = variable "d"

variable :: String -> Sort
variable v = Variable (SortVariable (LexicalFastString (fsLit v)))

decls :: [Sort] -> MacroSort
decls ps = MacroSort {parameters = ps, result = ReturnsDecls}

swapS, allOfS, sameS, tyOnlyS :: MacroSort
swapS = macroOf [pairS] expr
allOfS = macroOf [listOf expr] expr
sameS = macroOf [sortA] sortA
tyOnlyS = macroOf [] tyS

-- | The macros the tests know.
macros :: [(String, MacroSort)]
macros =
  [ ("swap", swapS),
    ("allOf", allOfS),
    ("user", macroOf [] desc),
    ("counter", decls [varS]),
    ("typeOf", macroOf [Annotated expr tyS] tyS),
    ("f", macroOf [expr] expr),
    ("g", macroOf [tyS] tyS),
    ("k", macroOf [expr] tyS),
    ("same", sameS),
    ("answer", macroOf [] expr),
    ("tyOnly", tyOnlyS),
    ("applyTo", macroOf [expr, Macro (macroOf [expr] expr)] expr),
    ("applyPoly", macroOf [sortA, Macro (macroOf [sortA] sortB)] sortB),
    ("pair", macroOf [sortA, sortA] (Tuple sortA sortA [])),
    ("both", macroOf [sortA, sortB] (Tuple sortA sortB [])),
    ("pick", macroOf [sortA, sortA] sortA),
    ("listy", macroOf [listOf sortA] expr),
    ("listIn", macroOf [Tuple (listOf sortA) expr []] expr),
    ("lists", macroOf [listOf (listOf sortA)] expr),
    ("pairs", macroOf [listOf (Tuple sortA expr [])] expr),
    ("fstP", macroOf [Tuple sortA expr []] sortA),
    ("swapAB", macroOf [sortA, sortB] (Tuple sortB sortA [])),
    ("toTy", macroOf [expr] tyS),
    ("toPair", macroOf [expr, expr] expr),
    ("callWith", macroOf [Macro (macroOf [expr] expr)] expr),
    ("useMacro", macroOf [sortA, Macro (macroOf [sortA] expr)] expr),
    ("hof", macroOf [Macro (macroOf [Macro (macroOf [varS] sortB)] sortC)] expr),
    ("dd", decls [Macro (decls [varS])]),
    ("forEach", decls [sortA, Macro (decls [sortA])]),
    ("withEndo", macroOf [Macro (macroOf [sortA] sortA)] expr),
    ("outline", macroOf [dataDescS] expr),
    ("conC", macroOf [] conS),
    ("mkVar", macroOf [varS] expr),
    ("ofTy", macroOf [tyS] expr),
    ("tyOfAll", macroOf [listOf expr] tyS)
  ]

-- | Look a macro name up by its spelling.
macroLookup :: LocatedN RdrName -> Identity MacroLookup
macroLookup n = Identity $ case occNameString (rdrNameOcc (unLoc n)) of
  "held" -> MacroHeld (mkVarOcc "held")
  "alias" -> NotMacro
  "amb" -> MacroAmbiguous (other "A") (other "B" :| [])
  "skipped" -> MacroSkipped
  "sourced" -> ThroughSource
  "tableless" -> NoTableIn (moduleNamed "Lib")
  "descOf" -> IsMacro descOfEntity (macroOf [conS] dataDescS)
  s -> maybe MacroNotInScope (IsMacro (Entity testModule (mkVarOcc s))) (lookup s macros)
  where
    other m = Entity (moduleNamed m) (mkVarOcc "swap")

-- | Look up the type named after descOf.
typeLookup :: LocatedN RdrName -> Identity TypeLookup
typeLookup n = Identity $ case occNameString (rdrNameOcc (unLoc n)) of
  "Missing" -> TypeNamed (TypeNotFound NotDeclared)
  "Late" -> TypeNamed (TypeNotFound DeclaredAfterSplice)
  "Amb" -> TypeNamed (TypeAmbiguous (other "A") (other "B" :| []))
  "Ext" -> TypeNamed (TypeNotLocal (other "Lib"))
  "Param" -> TypeNamed (TypeUnsupported noSrcSpan HasTypeParameters)
  "Later" -> TypeDeferred
  s -> TypeNamed (IsLocalType (Entity testModule (mkTcOcc s)))
  where
    other m = Entity (moduleNamed m) (mkTcOcc "T")

-- Reading

-- | How a body is written.
data Kind = ExprText | TypeText | DeclsText

-- | A body, as text.
data Source = Source {kind :: Kind, text :: String}

-- | Read a body and check it as the body of a macro, against a result.
checkedText :: Toolchain -> Vars -> Source -> Result -> IO (Either String Term)
checkedText tc = checkedTextIn tc []

-- | 'checkedText', with more extensions.
checkedTextIn ::
  Toolchain -> [String] -> Vars -> Source -> Result -> IO (Either String Term)
checkedTextIn tc exts vs s res = do
  r <- readTextIn tc exts vs [] s
  pure $
    r >>= \(env, t) -> case runIdentity (checkBody env (writtenOf s) m res t) of
      Signature.Readable x -> Right x.term
      v -> Left (outcome (.term) v)
  where
    m = mkRdrUnqual (mkVarOcc "m")

spreadTests :: Toolchain -> [Test]
spreadTests tc =
  [ gives tc exprs (ex "[1, spread xs]") (At (listOf expr)) (ok "[1, spread <xs>]"),
    gives tc types (ex "[1, spread xs]") (At (listOf expr)) (inSpread exprLists tysFound),
    gives tc exprs (ex "f 1 (spread xs)") (At expr) (ok "f 1 (spread <xs>)"),
    gives tc exprs (ex "(1, spread xs)") (At expr) (ok "(1, spread <xs>)"),
    gives tc exprs (ex "[spread [1, 2]]") (At expr) (ok "[spread [1, 2]]"),
    gives tc exprs (ty "T (spread xs)") (At tyS) (inSpread typeLists exprsFound),
    gives tc types (ty "T (spread xs)") (At tyS) (ok "T (spread <xs>)"),
    gives
      tc
      types
      (ex "\\y -> f y (spread xs)")
      (At expr)
      (inSpread exprLists tysFound),
    gives
      tc
      types
      (ds "data T = T {spread :: xs}")
      (Body ReturnsDecls)
      (inSpread "[Var ::: Ty]" tysFound),
    gives
      tc
      types
      (ds "data T = Spread xs")
      (Body ReturnsDecls)
      (inSpread "[Constr]" tysFound),
    gives
      tc
      types
      (ds "data T = T (spread xs)")
      (Body ReturnsDecls)
      (ok "{d: data T = T Hole%0 | Hole%0 = <xs>}"),
    -- In code: names and strings, in a term and in opaque code.
    gives tc vars (ex "f 1 (spread xs)") (At expr) (ok "f 1 (spread <xs>)"),
    gives tc cons (ex "f 1 (spread xs)") (At expr) (ok "f 1 (spread <xs>)"),
    gives tc strs (ex "f 1 (spread xs)") (At expr) (ok "f 1 (spread <xs>)"),
    gives tc vars (ex "\\y -> f y (spread xs)") (At expr) opaque,
    gives tc cons (ex "\\y -> f y (spread xs)") (At expr) opaque,
    gives tc strs (ex "\\y -> f y (spread xs)") (At expr) opaque,
    gives tc vars (ty "T (spread xs)") (At tyS) (ok "T (spread <xs>)"),
    gives tc cons (ty "T (spread xs)") (At tyS) (ok "T (spread <xs>)"),
    gives tc strs (ty "T (spread xs)") (At tyS) (inSpread typeLists strsFound),
    gives
      tc
      vars
      (ds "data T = T Int deriving (spread xs)")
      (Body ReturnsDecls)
      (ok "{d: data T = T Int deriving (Hole%0) | Hole%0 = <xs>}"),
    gives
      tc
      strs
      (ds "data T = T (spread xs)")
      (Body ReturnsDecls)
      (inSpread typeLists strsFound),
    -- A chain, by its tail.
    gives
      tc
      (("v", varS) : vars)
      (ex "f (spread (v : xs))")
      (At expr)
      (ok "f (spread (<v> : <xs>))"),
    gives
      tc
      vars
      (ex "f (spread (1 : xs))")
      (At expr)
      (inSpread "Var" "'1', an expression"),
    -- A use, by its result.
    gives
      tc
      vars
      (ex "f (spread (expand same xs))")
      (At expr)
      (ok "f (spread (expand same <xs>))"),
    gives
      tc
      types
      (ex "f (spread (expand same xs))")
      (At expr)
      (inResult "same" exprTails "'expand same xs', a use of sort [Ty]"),
    gives
      tc
      []
      (ex "f (spread (expand skipped))")
      (At expr)
      (ok "f (spread (expand skipped))"),
    -- Metadata on the list.
    gives
      tc
      vars
      (ex "f (spread (xs :@ Opt))")
      (At expr)
      (ok "f (spread (<xs> :@ Opt))"),
    gives
      tc
      (("v", varS) : vars)
      (ex "f (spread (v : (xs :@ Opt)))")
      (At expr)
      (ok "f (spread (<v> : (<xs> :@ Opt)))"),
    gives
      tc
      []
      (ex "\\o -> f (spread o)")
      (Body (Returns expr))
      (inSpread exprLists "'o', a local binder of the body"),
    -- In a list of terms: as in code at [Expr] and [Ty], else exactly the
    -- sort of the list.
    gives tc vars (ex "[1, spread xs]") (At (listOf expr)) (ok "[1, spread <xs>]"),
    gives tc cons (ex "[1, spread xs]") (At (listOf expr)) (ok "[1, spread <xs>]"),
    gives tc strs (ex "[1, spread xs]") (At (listOf expr)) (ok "[1, spread <xs>]"),
    gives tc vars (ex "[spread xs]") (At (listOf tyS)) (ok "[spread <xs>]"),
    gives tc cons (ex "[spread xs]") (At (listOf tyS)) (ok "[spread <xs>]"),
    gives tc strs (ex "[spread xs]") (At (listOf tyS)) (inSpread typeLists strsFound),
    gives tc exprs (ex "[spread xs]") (At (listOf tyS)) (inSpread typeLists exprsFound),
    gives tc vars (ty "[Int, spread xs]") (At (listOf tyS)) (ok "[Int, spread <xs>]"),
    gives tc cons (ty "[Int, spread xs]") (At (listOf tyS)) (ok "[Int, spread <xs>]"),
    gives
      tc
      strs
      (ty "[Int, spread xs]")
      (At (listOf tyS))
      (inSpread typeLists strsFound),
    gives
      tc
      exprs
      (ty "[Int, spread xs]")
      (At (listOf tyS))
      (inSpread typeLists exprsFound),
    gives tc strs (ex "[spread xs]") (At (listOf varS)) (inSpread "[Var]" strsFound),
    gives tc vars (ex "[spread xs]") (At (listOf conS)) (inSpread "[Con]" varsFound),
    gives
      tc
      (("v", varS) : vars)
      (ex "[spread (v : xs)]")
      (At (listOf expr))
      (ok "[spread (<v> : <xs>)]"),
    gives
      tc
      vars
      (ex "[spread (1 : xs)]")
      (At (listOf expr))
      (inSpread "Var" "'1', an expression"),
    gives tc types (ex "[spread (1 : xs)]") (At (listOf expr)) (wrongTail "xs"),
    gives
      tc
      vars
      (ex "[spread (expand same xs)]")
      (At (listOf expr))
      (ok "[spread (expand same <xs>)]"),
    gives
      tc
      types
      (ex "[spread (expand same xs)]")
      (At (listOf expr))
      (inResult "same" exprTails "'expand same xs', a use of sort [Ty]"),
    gives
      tc
      []
      (ex "[spread (expand skipped)]")
      (At (listOf expr))
      (ok "[spread (expand skipped)]"),
    gives
      tc
      vars
      (ex "[spread (xs :@ Opt)]")
      (At (listOf expr))
      (ok "[spread (<xs> :@ Opt)]"),
    gives
      tc
      vars
      (ex "f (spread [1, spread xs])")
      (At expr)
      (ok "f (spread [1, spread <xs>])"),
    -- The tail of a chain that is not under a spread is exact.
    gives
      tc
      (("v", varS) : vars)
      (ex "v : xs")
      (At (listOf expr))
      (inArg "[Expr]" varsFound),
    -- The brackets that end a chain are a list like any other.
    gives
      tc
      (("v", varS) : vars)
      (ex "v : [spread xs]")
      (At (listOf expr))
      (ok "[<v>, spread <xs>]"),
    gives
      tc
      (("v", varS) : vars)
      (ex "v : 1 : [spread xs, 2]")
      (At (listOf expr))
      (ok "[<v>, 1, spread <xs>, 2]"),
    gives
      tc
      (("v", varS) : vars)
      (ex "v : (1 : [spread xs])")
      (At (listOf expr))
      (ok "[<v>, 1, spread <xs>]"),
    gives
      tc
      types
      (ex "1 : [spread xs]")
      (At (listOf expr))
      (inSpread exprLists tysFound),
    gives
      tc
      (("v", varS) : vars)
      (ty "v : [spread xs]")
      (At (listOf tyS))
      (ok "[<v>, spread <xs>]"),
    gives
      tc
      (("v", varS) : vars)
      (ty "v : Int : [spread xs, Bool]")
      (At (listOf tyS))
      (ok "[<v>, Int, spread <xs>, Bool]"),
    gives
      tc
      (("v", varS) : vars)
      (ty "v : (Int : [spread xs])")
      (At (listOf tyS))
      (ok "[<v>, Int, spread <xs>]"),
    gives
      tc
      vars
      (ty "Int : []")
      (At (listOf tyS))
      (ok "[Int]"),
    gives
      tc
      strs
      (ty "Int : [spread xs]")
      (At (listOf tyS))
      (inSpread typeLists strsFound),
    gives
      tc
      vars
      (ex "[spread xs]")
      (Body (Returns (listOf expr)))
      (ok "[spread <xs>]"),
    -- A part of a structure, before its size or number of fields.
    gives tc exprs (ex "(1, spread xs)") (At pairS) inStructure,
    gives tc exprs (ex "(spread xs, 1, 2)") (At pairS) inStructure,
    gives tc exprs (ex "Record T (spread xs)") (At desc) inStructure,
    gives tc exprs (ex "Record (spread xs)") (At desc) inStructure,
    gives tc exprs (ex "x :@ Key (spread xs)") (At expr) inStructure,
    -- The pending path.
    gives
      tc
      exprs
      (ex "expand listy [spread xs]")
      inExpr
      (ok "expand listy [spread <xs>]"),
    gives tc exprs (ex "expand fstP (spread xs, 1)") inExpr inStructure
  ]
  where
    exprs = [("xs", listOf expr)]
    types = [("xs", listOf tyS)]
    vars = [("xs", listOf varS)]
    cons = [("xs", listOf conS)]
    strs = [("xs", listOf strS)]
    opaque = ok "{e: \\ y -> f y Hole%0 | Hole%0 = <xs>}"
    varsFound = "'xs', a variable of sort [Var]"
    strsFound = "'xs', a variable of sort [Str]"
    tysFound = "'xs', a variable of sort [Ty]"
    exprsFound = "'xs', a variable of sort [Expr]"
    inStructure =
      "'spread' cannot be part of a tuple or tag that is read as a structure, not as code"
    inExpr = Outermost UseInExpression

-- | A local binder of the body is accepted only at Expr, whatever the
-- path to the sort.
localBinderTests :: Toolchain -> [Test]
localBinderTests tc =
  [ gives
      tc
      []
      (ex "\\o -> expand f o")
      (Body (Returns expr))
      (ok "{e: \\ o -> Hole%0 | Hole%0 = expand f o}"),
    gives tc [] (ex "\\o -> expand mkVar o") body (local "first" "mkVar" "Var" "o"),
    gives tc [] (ex "\\o -> expand ofTy o") body (local "first" "ofTy" "Ty" "o"),
    gives
      tc
      []
      (ex "\\f -> expand callWith f")
      (Body (Returns expr))
      (local "first" "callWith" "Macro (Expr -> Expr)" "f"),
    -- The sort variable is fixed by v first.
    gives
      tc
      [("v", varS)]
      (ex "\\o -> expand pick v o")
      (Body (Returns expr))
      (local "second" "pick" "Var" "o"),
    -- A macro sort with a variable: pending, then looked up by name.
    gives
      tc
      []
      (ex "\\f -> expand useMacro 1 f")
      (Body (Returns expr))
      (local "second" "useMacro" "Macro (a -> Expr)" "f"),
    -- In a loop: the raw loop is scoped before the check.
    gives
      tc
      [("cs", listOf conS)]
      (ex "\\o -> each [ expand mkVar o | C <- cs ]")
      (Body (Returns expr))
      (local "first" "mkVar" "Var" "o"),
    -- The function of an equation loop in a let.
    gives
      tc
      [("cs", listOf conS)]
      (ex "let each f C | C <- cs = True in expand mkVar f")
      (Body (Returns expr))
      (local "first" "mkVar" "Var" "f")
  ]
  where
    body = Body (Returns expr)
    local n m e x =
      mismatchIn
        ("in the " ++ n ++ " argument of '" ++ m ++ "'")
        e
        ("'" ++ x ++ "', a local binder of the body")

loopTests :: Toolchain -> [Test]
loopTests tc =
  [ -- The sort of the elements, by the list.
    gives tc exprs (ex "each [x | x <- xs]") (At exprList) (ok "each [<x> | x <- <xs>]"),
    gives
      tc
      []
      (ex "each [x | x <- [1, 2]]")
      (At exprList)
      (ok "each [<x> | x <- [1, 2]]"),
    gives
      tc
      [("vs", listOf varS)]
      (ex "each [y | y <- [spread vs]]")
      (At exprList)
      (ok "each [<y> | y <- [spread <vs>]]"),
    gives tc cons (ex "each [C | C <- cs]") (At conList) (ok "each [<C> | C <- <cs>]"),
    gives
      tc
      cons
      (ex "each [C | C <- B : cs]")
      (At conList)
      (ok "each [<C> | C <- B : <cs>]"),
    gives
      tc
      []
      (ex "each [y | y <- 1 : each [x | x <- [2]]]")
      (At exprList)
      (ok "each [<y> | y <- 1 : each [<x> | x <- [2]]]"),
    gives
      tc
      []
      (ex "each [x | x <- expand tyOnly]")
      (At exprList)
      (inGenerator "'expand tyOnly', a use of sort Ty"),
    gives
      tc
      [("x", expr)]
      (ex "each [y | y <- x]")
      (At exprList)
      (inGenerator "'x', a variable of sort Expr"),
    gives
      tc
      []
      (ex "each [y | y <- (1, 2)]")
      (At exprList)
      (inGenerator "'(1, 2)', an expression"),
    gives
      tc
      cons
      (ex "each [C | C <- 1 : cs]")
      (At conList)
      (mismatchIn "in the list of a generator" "Con" "'1', an expression"),
    -- A use taken as it is: the loop stays as it is, with no message.
    gives
      tc
      []
      (ex "each [x | x <- expand skipped]")
      (At exprList)
      (ok "each [x | x <- expand skipped]"),
    -- The element, at the sort of the list's elements, or as code.
    gives
      tc
      cons
      (ex "each [1 | C <- cs]")
      (At conList)
      (inArg "Con" "'1', an expression"),
    gives
      tc
      exprs
      (ex "each [x + 1 | x <- xs]")
      (At expr)
      (ok "each [{e: Hole%0 + 1 | Hole%0 = <x>} | x <- <xs>]"),
    -- The pattern.
    gives
      tc
      exprs
      (ex "each [1 | 0 <- xs]")
      (At exprList)
      "The generator pattern '0' can fail on an element of its list",
    gives
      tc
      cons
      (ex "each [1 | [] <- cs]")
      (At exprList)
      "Wrong sort in a pattern expected: Con found: '[]', a list pattern",
    -- Clashes and lets.
    gives
      tc
      (("x", expr) : exprs)
      (ex "each [x | x <- xs]")
      (At exprList)
      (twice "x" "Test.hs:2:16: loop variable <no location info>: head variable"),
    givesWith
      tc
      (("p", varS) : exprs)
      ["p"]
      (ex "each [x | x <- xs, let p = \"q\"]")
      (At exprList)
      (twice "p" "Test.hs:2:29: second binding <no location info>: first binding"),
    gives
      tc
      exprs
      (ex "each [x | x <- xs, x <- xs]")
      (At exprList)
      (twice "x" "Test.hs:2:16: first binding Test.hs:2:25: second binding"),
    gives
      tc
      cons
      (ex "each [n | C <- cs, let n = show C]")
      (At exprList)
      (ok "each [<n> | C <- <cs>, let ..]"),
    givesWith
      tc
      (("p", varS) : cons)
      ["p"]
      (ex "each [n | C <- cs, let n = p ++ C]")
      (At (listOf varS))
      (ok "each [<n> | C <- <cs>, let ..]"),
    -- A let only: one copy.
    gives
      tc
      [("t", conS)]
      (ex "each [n | let n = show t]")
      (At exprList)
      (ok "each [<n> | let ..]"),
    -- The pending path.
    gives
      tc
      exprs
      (ex "expand listy (each [x | x <- xs])")
      (Outermost UseInExpression)
      (ok "expand listy each [<x> | x <- <xs>]"),
    -- In code: an equation loop.
    gives
      tc
      cons
      (ds "each f C | C <- cs = 1")
      (Body ReturnsDecls)
      (ok "{d: Hole%0 | Hole%0 = each {{d: f Hole%0 = 1 | Hole%0 = <C>} | C <- <cs>}}")
  ]
  where
    exprs = [("xs", listOf expr)]
    cons = [("cs", listOf conS)]
    exprList = listOf expr
    conList = listOf conS
    inGenerator = mismatchIn "in the list of a generator" "a list of any sort"
    -- Positions in source order. A name of the test's scope has none.
    twice x ls = "'" ++ x ++ "' is bound twice " ++ ls

ex, ty, ds :: String -> Source
ex = Source ExprText
ty = Source TypeText
ds = Source DeclsText

-- | A head variable and its sort.
type Vars = [(String, Sort)]

-- | The module text of a body.
moduleText :: Source -> String
moduleText s = "module Test where\nx = " ++ rhs ++ "\n"
  where
    rhs = case s.kind of
      ExprText -> "(" ++ s.text ++ ")"
      TypeText -> "[t| " ++ s.text ++ " |]"
      DeclsText -> "[d| " ++ s.text ++ " |]"

-- | What is in scope: the variables, some of them placeholders.
testScope :: Vars -> [String] -> Scope
testScope vs ps =
  Scope
    { variables =
        Map.fromList
          [ (key v, MkScopeVariable {kind = HeadVariable, variable = variableOf v srt})
          | (v, srt) <- vs,
            v `notElem` ps
          ],
      placeholders =
        Map.fromList
          [ (key v, MkPlaceholder {name = named v, sort = srt})
          | (v, srt) <- vs,
            v `elem` ps
          ]
    }
  where
    key v = LexicalFastString (fsLit v)
    named v = noLocA (mkRdrUnqual (mkVarOcc v))
    variableOf v srt = Pattern.Variable {name = named v, sort = srt}

-- | Read a body, and give the environment to check it in.
readText :: Toolchain -> Vars -> Source -> IO (Either String (Env Identity, Term))
readText tc vs = readTextWith tc vs []

-- | 'readText', with some of the variables placeholders.
readTextWith ::
  Toolchain -> Vars -> [String] -> Source -> IO (Either String (Env Identity, Term))
readTextWith tc = readTextIn tc []

-- | 'readTextWith', with more extensions.
readTextIn ::
  Toolchain ->
  [String] ->
  Vars ->
  [String] ->
  Source ->
  IO (Either String (Env Identity, Term))
readTextIn tc more vs ps s = do
  let src = moduleText s
      extensions =
        baseExtensions ++ ["TemplateHaskell", "LambdaCase", "ScopedTypeVariables"] ++ more
      variables = Map.fromList [(LexicalFastString (fsLit v), srt) | (v, srt) <- vs]
      env =
        Env
          { lookups,
            macro = macroLookup,
            typeName = typeLookup,
            scope = testScope vs ps,
            here = testModule,
            -- No shapes: loop tests use none.
            fallible = \p -> pure (canFail Map.empty p),
            unused = \_ -> pure (),
            localNames = Set.empty,
            shown = \sp d -> Shown (text (snippet (Just src) sp d))
          }
      -- As for a macro's body: see "Macrame.Internal.Bodies".
      got r = case runIdentity r of
        Got t -> Right (env {localNames = bound t}, t)
        Rejected e -> Left ("rejected: " ++ show (map render (toList e)))
      bound t = locallyBound (scopingOf NoRequiredTypeArguments t)
  parsed <- parseModuleText tc extensions src
  pure $ case parsed >>= firstRhs of
    Nothing -> Left "does not parse"
    Just rhs -> case (s.kind, wholeBodyQuotation rhs) of
      (ExprText, _) -> got (readBodyExpr tags testModule variables rhs)
      (TypeText, Just (TyBody _ t)) -> got (readBodyType tags testModule variables t)
      (DeclsText, Just (DeclsBody at b)) ->
        got (readBodyDecls tags testModule variables at b)
      _ -> Left "not the right quotation"

writtenOf :: Source -> WrittenAs
writtenOf s = case s.kind of
  TypeText -> AsType
  _ -> AsExpression

-- Checks

-- | A diagnostic on one line, without the prefix.
render :: Diagnostic -> String
render d = drop (length prefix) (unwords (words oneLine))
  where
    prefix = "[Macrame] "
    oneLine = showSDocOneLine defaultSDocContext (message d)

-- | A verdict as text.
outcome :: (a -> Term) -> Signature.Verdict a -> String
outcome termOf v = case v of
  Signature.Readable a -> "ok " ++ showSDocOneLine defaultSDocContext (pprTerm (termOf a))
  Signature.Unreadable e -> intercalate " | " (map render (toList e))
  Signature.Blocked bs -> "blocked" ++ concatMap blocker (toList bs)
  where
    blocker b =
      " "
        ++ reason b.reason
        ++ case b.at of
          Just (RealSrcSpan r _) -> " col " ++ show (srcSpanStartCol r)
          _ -> ""
    reason r = case r of
      InvolvesSuspended o -> "InvolvesSuspended " ++ occNameString o
      _ -> "other"

-- | What a test checks.
data How
  = -- | Against a sort, as the first argument of @f@.
    At Sort
  | -- | As the body of @m@.
    Body Result
  | -- | As an outermost use.
    Outermost UsePlace

-- | Check a body, and compare the outcome.
gives :: Toolchain -> Vars -> Source -> How -> String -> Test
gives tc vs = givesWith tc vs []

-- | 'gives', with some of the variables placeholders.
givesWith :: Toolchain -> Vars -> [String] -> Source -> How -> String -> Test
givesWith tc vs ps s how want = Test ("check: " ++ s.text ++ " " ++ describeHow) $ do
  r <- readTextWith tc vs ps s
  pure $ case r of
    Left e -> FailedWith e
    Right (env, t) ->
      let got = case how of
            At srt -> outcome id (runIdentity (checkTerm env (writtenOf s) inF srt t))
            Body res ->
              outcome (.term) (runIdentity (checkBody env (writtenOf s) m res t))
            Outermost p -> outcome (.term) (runIdentity (checkUse env p t))
       in if got == want then Passed else FailedWith ("got " ++ show got)
  where
    inF = InArgument Argument {macro = mkRdrUnqual (mkVarOcc "f"), position = 1}
    m = mkRdrUnqual (mkVarOcc "m")
    describeHow = case how of
      At _ -> "at a sort"
      Body _ -> "as a body"
      Outermost _ -> "as a use"

-- | Accepted, and printed like this.
ok :: String -> String
ok = ("ok " ++)

-- | A mismatch in the first argument of @f@.
inArg :: String -> String -> String
inArg = mismatchIn "in the first argument of 'f'"

mismatchIn :: String -> String -> String -> String
mismatchIn p e f = "Wrong sort " ++ p ++ " expected: " ++ e ++ " found: " ++ f

forName :: String -> String -> String -> String
forName x = mismatchIn ("for '" ++ x ++ "'")

inResult :: String -> String -> String -> String
inResult x = mismatchIn ("in the result of '" ++ x ++ "'")

-- | A mismatch in the list of a spread.
inSpread :: String -> String -> String
inSpread = mismatchIn "in the list of a spread"

-- | The lists a spread takes, where the elements are code. 'exprTails'
-- is for the tail of a chain, or a use.
exprLists, exprTails, typeLists :: String
exprLists = "[Expr], [Var], [Con], [Str] or [Local]"
exprTails = "[Expr], [Var], [Con] or [Str]"
typeLists = "[Ty], [Var] or [Con]"

-- | A spread chain that ends in this @[Ty]@ variable, where the elements
-- are expressions. The same text at @[Expr]@ and at @[a]@.
wrongTail :: String -> String
wrongTail x = inSpread exprTails ("'" ++ x ++ "', a variable of sort [Ty]")

-- | What a hole takes from a variable, and from a use.
exprHole, useHole, typeHole :: String
exprHole = "Expr, Var, Con, Str or Local"
useHole = "Expr, Var, Con or Str"
typeHole = "Ty, Var or Con"

-- | All check tests.
checkTests :: Toolchain -> [Test]
checkTests tc =
  structureTests tc
    ++ codeTests tc
    ++ nameTests tc
    ++ macroTests tc
    ++ holeTests tc
    ++ useTests tc
    ++ bodyTests tc
    ++ polymorphicUseTests tc
    ++ rigidTests tc
    ++ lookupTests tc
    ++ placeholderTests tc
    ++ freshListTests tc
    ++ freshNameTests tc
    ++ descOfTests tc
    ++ spreadTests tc
    ++ loopTests tc
    ++ localBinderTests tc
    ++ verdictTests
    ++ [respelling]

structureTests :: Toolchain -> [Test]
structureTests tc =
  [ gives tc [] (ex "[1, 2]") (At (listOf expr)) (ok "[1, 2]"),
    gives
      tc
      [("g", expr), ("gs", listOf expr)]
      (ex "g : gs")
      (At (listOf expr))
      (ok "<g> : <gs>"),
    gives
      tc
      [("x", expr), ("gs", listOf expr)]
      (ex "x : expand allOf gs")
      (At (listOf expr))
      (inResult "allOf" "[Expr]" "'expand allOf gs', a use of sort Expr"),
    gives
      tc
      [("x", expr)]
      (ex "1 : x")
      (At (listOf expr))
      (inArg "[Expr]" "'x', a variable of sort Expr"),
    gives tc [] (ex "1") (At (listOf expr)) (inArg "[Expr]" "'1', an expression"),
    gives tc [] (ty "[]") (At (listOf tyS)) (ok "[]"),
    gives
      tc
      []
      (ex "type Int")
      (At (listOf tyS))
      (inArg "[Ty]" "'type Int', an expression"),
    gives tc [] (ex "(1, 2)") (At pairS) (ok "(1, 2)"),
    gives
      tc
      []
      (ex "(1, 2, 3)")
      (At pairS)
      (inArg "(Expr, Expr)" "'(1, 2, 3)', an expression"),
    gives tc [] (ex "()") (At Unit) (ok "()"),
    gives tc [("t", tyS)] (ex "(1, t)") (At (Tuple expr tyS [])) (ok "(1, <t>)"),
    gives tc [] (ex "x :: t") (At field) (ok "(x :: t)"),
    gives tc [] (ex "1 :: Int") (At field) (inArg "Var" "'1', an expression"),
    gives tc [] (ex "x") (At field) (inArg "Var ::: Ty" "'x', an expression"),
    gives tc [] (ex "Record T [a :: Int]") (At desc) (ok "Record T [(a :: Int)]"),
    gives tc [] (ex "Sum T []") (At desc) (ok "Sum T []"),
    gives
      tc
      []
      (ex "Record T")
      (At desc)
      "The tag 'Record' takes 2 fields, but is given 1",
    gives
      tc
      []
      (ex "Recrod T []")
      (At desc)
      "The tag 'Recrod' is not a data constructor in scope",
    gives
      tc
      []
      (ex "Amb")
      (At desc)
      "The tag 'Amb' is ambiguous: it could be Test.Amb or B.Amb",
    gives tc [] (ex "Key \"a\"") (At desc) (inArg "Desc" "'Key \"a\"', an expression"),
    gives tc [] (ty "Record T []") (At desc) (ok "Record T []"),
    gives tc [] (ty "Record T '[]") (At desc) (inArg "[Var ::: Ty]" "''[]', a type"),
    gives tc [] (ex "1") (At sortA) (inArg "a" "'1', an expression"),
    gives tc [] (ex "[1]") (At (listOf sortA)) (inArg "a" "'1', an expression"),
    gives tc [] (ex "1") (At (listOf sortA)) (inArg "[a]" "'1', an expression"),
    gives tc [] (ex "x :@ Key \"a\"") (At expr) (ok "x :@ Key \"a\""),
    gives tc [] (ex "x :@ Key 1") (At expr) (inArg "Str" "'1', an expression"),
    gives tc [] (ex "x :@ Key") (At expr) "The tag 'Key' takes 1 field, but is given 0",
    gives
      tc
      [("xs", listOf expr)]
      (ex "xs :@ Key 1")
      (At (listOf expr))
      (inArg "Str" "'1', an expression")
  ]

codeTests :: Toolchain -> [Test]
codeTests tc =
  [ gives tc [] (ex "f x") (At expr) (ok "f x"),
    gives tc [("x", expr)] (ex "x") (At expr) (ok "<x>"),
    gives
      tc
      [("xs", listOf expr)]
      (ex "xs")
      (At expr)
      (forName "xs" exprHole "'xs', a variable of sort [Expr]"),
    gives tc [] (ex "type (Maybe Int)") (At expr) (ok "type (Maybe Int)"),
    gives tc [] (ty "Maybe Int") (At expr) (inArg "Expr" "'Maybe Int', a type"),
    gives tc [] (ty "T") (At expr) (ok "T"),
    gives tc [] (ty "\"s\"") (At expr) (ok "\"s\""),
    gives
      tc
      []
      (ex "\\w -> w :@ Opt")
      (At expr)
      (ok "{e: \\ w -> Hole%0 | Hole%0 = w :@ Opt}"),
    gives tc [] (ex "\\w -> w :@ Key 1") (At expr) (inArg "Str" "'1', an expression"),
    gives
      tc
      []
      (ty "expand k (expand g Int)")
      (At tyS)
      (inResult "g" useHole "'expand g Int', a use of sort Ty"),
    gives tc [("t", tyS)] (ty "Maybe t") (At tyS) (ok "Maybe <t>"),
    gives tc [] (ex "Int") (At tyS) (ok "Int"),
    gives tc [] (ex "type (Maybe Int)") (At tyS) (ok "Maybe Int"),
    gives tc [] (ex "Maybe Int") (At tyS) (inArg "Ty" "'Maybe Int', an expression"),
    gives tc [] (ex "3") (At tyS) (inArg "Ty" "'3', an expression"),
    gives tc [] (ty "(a :: k)") (At tyS) (ok "(a :: k)")
  ]

nameTests :: Toolchain -> [Test]
nameTests tc =
  [ gives tc [] (ex "x") (At varS) (ok "x"),
    gives tc [] (ex "M.x") (At varS) (ok "M.x"),
    gives tc [] (ex "Foo") (At varS) (inArg "Var" "'Foo', an uppercase name"),
    gives tc [] (ex "(+)") (At varS) (inArg "Var" "'(+)', an operator"),
    gives tc [] (ex "1") (At varS) (inArg "Var" "'1', an expression"),
    gives tc [] (ex "Foo") (At conS) (ok "Foo"),
    gives tc [] (ex "M.T") (At conS) (ok "M.T"),
    gives tc [] (ex "foo") (At conS) (inArg "Con" "'foo', a lowercase name"),
    gives tc [] (ex "type T") (At conS) (inArg "Con" "'type T', an expression"),
    gives tc [] (ex "\"s\"") (At strS) (ok "\"s\""),
    gives tc [] (ex "1") (At strS) (inArg "Str" "'1', an expression")
  ]

macroTests :: Toolchain -> [Test]
macroTests tc =
  [ gives tc [] (ex "swap") (At swapSort) (ok "swap"),
    gives
      tc
      []
      (ex "allOf")
      (At swapSort)
      ( mismatchIn
          "in the macro 'allOf', passed by name"
          "Macro ((Expr, Expr) -> Expr)"
          "'allOf', a macro of sort Macro ([Expr] -> Expr)"
      ),
    gives
      tc
      []
      (ex "same")
      (At swapSort)
      "The macro 'same' has sort variables, so it cannot be passed by name",
    gives
      tc
      []
      (ex "foo")
      (At swapSort)
      ( "'foo' is not in scope; a macro of sort Macro ((Expr, Expr) -> Expr) "
          ++ "is needed here"
      ),
    gives
      tc
      []
      (ex "alias")
      (At swapSort)
      "'alias' is not a macro: it has no 'macro' clauses",
    gives
      tc
      []
      (ex "sourced")
      (At swapSort)
      "'sourced' is a macro, but macros cannot be used through a {-# SOURCE #-} import",
    gives
      tc
      []
      (ex "tableless")
      (At swapSort)
      ( "'tableless' is a macro of module 'Lib', but 'Lib' has no macro table: "
          ++ "it was compiled without the plugin, or without code generation "
          ++ "in an earlier run of the compiler"
      ),
    gives
      tc
      []
      (ex "amb")
      (At swapSort)
      "The macro name 'amb' is ambiguous: it could be A.swap or B.swap",
    gives
      tc
      []
      (ex "f g")
      (At swapSort)
      (inArg "Macro ((Expr, Expr) -> Expr)" "'f g', an expression"),
    gives tc [("k", swapSort)] (ex "k") (At swapSort) (ok "<k>"),
    gives
      tc
      []
      (ex "swap")
      (At (Macro sameS))
      ( mismatchIn
          "in the macro 'swap', passed by name"
          "Macro (a -> a)"
          "'swap', a macro of sort Macro ((Expr, Expr) -> Expr)"
      ),
    gives tc [] (ex "skipped") (At swapSort) (ok "skipped"),
    gives tc [] (ex "held") (At swapSort) "blocked InvolvesSuspended held col 6"
  ]
  where
    swapSort = Macro swapS

holeTests :: Toolchain -> [Test]
holeTests tc =
  [ gives
      tc
      [("v", varS)]
      (ex "\\y -> v")
      (At expr)
      (ok "{e: \\ y -> Hole%0 | Hole%0 = <v>}"),
    gives
      tc
      [("xs", listOf expr)]
      (ex "\\y -> xs")
      (At expr)
      (forName "xs" exprHole "'xs', a variable of sort [Expr]"),
    gives
      tc
      [("t", tyS)]
      (ex "\\(y :: t) -> y")
      (At expr)
      (ok "{e: \\ (y :: Hole%0) -> y | Hole%0 = <t>}"),
    gives
      tc
      [("t", expr)]
      (ex "\\(y :: t) -> y")
      (At expr)
      (forName "t" typeHole "'t', a variable of sort Expr"),
    gives
      tc
      [("e", varS)]
      (ds "e = 1")
      (Body ReturnsDecls)
      (ok "{d: Hole%1 = 1 | Hole%0 = <e>, Hole%1 = <e>}"),
    gives
      tc
      [("e", expr)]
      (ds "e = 1")
      (Body ReturnsDecls)
      (forName "e" "Var" "'e', a variable of sort Expr"),
    gives
      tc
      [("C", conS)]
      (ds "data D = C")
      (Body ReturnsDecls)
      (ok "{d: data D = Hole%0 | Hole%0 = <C>}"),
    gives
      tc
      [("C", expr)]
      (ds "data D = C")
      (Body ReturnsDecls)
      (forName "C" "Con" "'C', a variable of sort Expr"),
    gives
      tc
      [("e", varS)]
      (ex "1 `e` 2")
      (At expr)
      (ok "{e: 1 `Hole%0` 2 | Hole%0 = <e>}"),
    gives
      tc
      [("e", expr)]
      (ex "1 `e` 2")
      (At expr)
      (forName "e" "Var" "'e', a variable of sort Expr"),
    gives
      tc
      [("e", varS)]
      (ex "\\e -> 1")
      (At expr)
      (ok "{e: \\ Hole%0 -> 1 | Hole%0 = <e>}"),
    gives
      tc
      [("e", strS)]
      (ex "\\e -> 1")
      (At expr)
      (ok "{e: \\ Hole%0 -> 1 | Hole%0 = <e>}"),
    gives
      tc
      [("e", expr)]
      (ex "\\e -> 1")
      (At expr)
      (forName "e" "Var or Str" "'e', a variable of sort Expr"),
    gives
      tc
      []
      (ds "expand counter foo")
      (Body ReturnsDecls)
      (ok "{d: Hole%0 | Hole%0 = expand counter foo}"),
    gives
      tc
      []
      (ds "expand swap (1, 2)")
      (Body ReturnsDecls)
      (inResult "swap" "Decls" "'expand swap (1, 2)', a use of sort Expr")
  ]

useTests :: Toolchain -> [Test]
useTests tc =
  [ gives
      tc
      []
      (ex "expand foo 1")
      inExpr
      "'foo' is not in scope; 'expand' needs the name of a macro",
    gives
      tc
      []
      (ex "expand amb 1")
      inExpr
      "The macro name 'amb' is ambiguous: it could be A.swap or B.swap",
    gives
      tc
      []
      (ex "expand alias 1")
      inExpr
      "'alias' is not a macro: it has no 'macro' clauses",
    gives tc [] (ex "expand swap 1 2") inExpr "'swap' takes 1 argument, but is given 2",
    gives
      tc
      []
      (ex "expand allOf 1")
      inExpr
      (mismatchIn "in the first argument of 'allOf'" "[Expr]" "'1', an expression"),
    gives
      tc
      []
      (ex "expand allOf (expand answer)")
      inExpr
      (inResult "answer" "[Expr]" "'expand answer', a use of sort Expr"),
    gives
      tc
      []
      (ex "expand user")
      inExpr
      (inResult "user" useHole "'expand user', a use of sort Desc"),
    gives
      tc
      []
      (ty "expand swap (1, 2)")
      (Outermost UseInType)
      (inResult "swap" typeHole "'expand swap (1, 2)', a use of sort Expr"),
    gives
      tc
      []
      (ex "expand swap (1, 2)")
      (Outermost UseAsLine)
      (inResult "swap" "Decls" "'expand swap (1, 2)', a use of sort Expr"),
    gives tc [] (ex "expand counter foo") (Outermost UseAsLine) (ok "expand counter foo"),
    gives
      tc
      []
      (ex "f (expand counter foo)")
      (At expr)
      (inResult "counter" useHole "'expand counter foo', a use of sort Decls"),
    gives
      tc
      []
      (ex "\\y -> expand user")
      (At expr)
      (inResult "user" useHole "'expand user', a use of sort Desc"),
    gives tc [] (ex "expand macro x") inExpr (ok "expand macro x"),
    gives
      tc
      [("k", Macro swapS)]
      (ex "expand k 1 2")
      inExpr
      "'k' takes 1 argument, but is given 2",
    gives tc [] (ex "expand skipped 1") inExpr (ok "expand skipped 1"),
    gives tc [] (ex "expand held 1") inExpr "blocked InvolvesSuspended held col 13",
    gives
      tc
      []
      (ex "expand swap (expand foo 1, expand held 2)")
      inExpr
      "blocked InvolvesSuspended held col 40",
    gives
      tc
      []
      (ex "expand applyTo 1 foo")
      inExpr
      ( "The second argument of 'applyTo' must be the name of a macro, but 'foo' "
          ++ "is not in scope"
      ),
    gives tc [] (ex "expand applyTo 1 f") inExpr (ok "expand applyTo 1 f")
  ]
  where
    inExpr = Outermost UseInExpression

bodyTests :: Toolchain -> [Test]
bodyTests tc =
  [ gives tc [] (ds "") (Body ReturnsDecls) (ok "{d: }"),
    gives tc [] (ex "tyOnly") (Body (Returns (Macro tyOnlyS))) (ok "tyOnly"),
    gives
      tc
      []
      (ex "foo")
      (Body (Returns (Macro tyOnlyS)))
      "'foo' is not in scope; a macro of sort Macro Ty is needed here",
    gives tc [("t", tyS)] (ty "Maybe t") (Body (Returns tyS)) (ok "Maybe <t>"),
    gives
      tc
      []
      (ty "Maybe Int")
      (Body (Returns expr))
      (mismatchIn "in the body of a clause of 'm'" "Expr" "'Maybe Int', a type")
  ]

-- | Placeholders: variables of sort Var, Con or Str, told apart only in
-- messages.
placeholderTests :: Toolchain -> [Test]
placeholderTests tc =
  [ givesWith
      tc
      [("getField", varS)]
      ["getField"]
      (ex "expand getField 1")
      (Body (Returns expr))
      (forName "getField" "Macro (...)" "'getField', a placeholder of sort Var"),
    givesWith
      tc
      [("g", varS)]
      ["g"]
      (ex "expand applyTo 1 g")
      (Body (Returns expr))
      ( mismatchIn
          "in the second argument of 'applyTo'"
          "Macro (Expr -> Expr)"
          "'g', a placeholder of sort Var"
      ),
    givesWith
      tc
      [("s", strS)]
      ["s"]
      (ds "s = 1")
      (Body ReturnsDecls)
      (forName "s" "Var" "'s', a placeholder of sort Str"),
    givesWith
      tc
      [("s", strS)]
      ["s"]
      (ex "\\case s -> True; _ -> False")
      (Body (Returns expr))
      (ok "{e: \\case Hole%0 -> True _ -> False | Hole%0 = <s>}"),
    givesWith
      tc
      [("Name", conS)]
      ["Name"]
      (ty "Name Int")
      (Body (Returns tyS))
      (ok "<Name> Int"),
    givesWith
      tc
      [("label", strS)]
      ["label"]
      (ex "expand same label")
      (At strS)
      (ok "expand same <label>"),
    givesWith
      tc
      [("label", strS)]
      ["label"]
      (ex "expand same label")
      (At varS)
      (inResult "same" "Var" "'expand same label', a use of sort Str")
  ]

-- | A fresh list, @xs@. Only a @Spread@ in a pattern, a generator and a
-- @spread@ in an expression take it. It fixes no sort variable.
freshListTests :: Toolchain -> [Test]
freshListTests tc =
  [ -- At a known sort.
    fresh (ex "xs") (At expr) (forName "xs" exprHole xs),
    fresh (ex "xs") (Body (Returns expr)) (forName "xs" exprHole xs),
    fresh (ex "1 : xs") (At expr) (forName "xs" exprHole xs),
    fresh (ex "\\y -> xs") (Body (Returns expr)) (forName "xs" exprHole xs),
    fresh (ex "xs") (At tyS) (forName "xs" typeHole xs),
    fresh (ty "Maybe xs") (Body (Returns tyS)) (forName "xs" typeHole xs),
    fresh (ex "\\xs -> 1") (Body (Returns expr)) (forName "xs" "Var or Str" xs),
    fresh (ds "xs = 1") (Body ReturnsDecls) (forName "xs" "Var" xs),
    fresh (ex "expand xs 1") inExpr (forName "xs" "Macro (...)" xs),
    fresh (ex "xs") (At (listOf expr)) (inArg "[Expr]" xs),
    fresh (ex "1 : xs") (At (listOf expr)) (inArg "[Expr]" xs),
    fresh (ex "xs") (At varS) (inArg "Var" xs),
    fresh (ex "xs") (At conS) (inArg "Con" xs),
    fresh (ex "xs") (At strS) (inArg "Str" xs),
    fresh (ex "xs") (At pairS) (inArg "(Expr, Expr)" xs),
    fresh (ex "xs") (At desc) (inArg "Desc" xs),
    fresh
      (ex "xs")
      (Body (Returns (listOf varS)))
      (mismatchIn "in the body of a clause of 'm'" "[Var]" xs),
    fresh
      (ex "xs")
      (Body ReturnsDecls)
      (mismatchIn "in the body of a clause of 'm'" "Decls" "'xs', an expression"),
    -- The list of a spread.
    fresh (ex "f (spread xs)") (At expr) (ok "f (spread <xs>)"),
    fresh (ex "[1, spread xs]") (At expr) (ok "[1, spread <xs>]"),
    fresh (ex "(1, spread xs)") (At expr) (ok "(1, spread <xs>)"),
    fresh
      (ex "\\y -> f y (spread xs)")
      (At expr)
      (ok "{e: \\ y -> f y Hole%0 | Hole%0 = <xs>}"),
    fresh (ex "[spread xs]") (At (listOf expr)) (ok "[spread <xs>]"),
    fresh (ex "1 : [spread xs]") (At (listOf expr)) (ok "[1, spread <xs>]"),
    fresh (ex "f (spread (1 : xs))") (At expr) (afterCons xs),
    fresh (ex "[spread (1 : 2 : xs)]") (At (listOf expr)) (afterCons xs),
    fresh
      (ex "f (spread (1 : e))")
      (At expr)
      (inSpread exprTails "'e', a variable of sort Expr"),
    fresh (ty "T (spread xs)") (At tyS) (inSpread typeLists xs),
    fresh (ex "[spread xs]") (At (listOf tyS)) (inSpread typeLists xs),
    fresh (ex "[spread xs]") (At (listOf varS)) (inSpread "[Var]" xs),
    fresh (ds "data T = Spread xs") (Body ReturnsDecls) (inSpread "[Constr]" xs),
    fresh
      (ds "data T = T {spread :: xs}")
      (Body ReturnsDecls)
      (inSpread "[Var ::: Ty]" xs),
    -- A Spread in a pattern.
    fresh
      (ex "\\(C (Spread xs)) -> 1")
      (At expr)
      (ok "{e: \\ (C Hole%0) -> 1 | Hole%0 = <xs>}"),
    fresh (ex "\\(C (Spread tys)) -> 1") (At expr) (inSpread "[Local]" tysFound),
    fresh
      (ex "\\(C (Spread ys)) -> 1")
      (At expr)
      (inSpread "[Local]" "'ys', a name that the clause does not bind"),
    fresh
      (ex "\\(C (Spread Xs)) -> 1")
      (At expr)
      (inSpread "[Local]" "'Xs', an uppercase name"),
    fresh
      (ex "\\ys (C (Spread ys)) -> 1")
      (At expr)
      (inSpread "[Local]" "'ys', a local binder of the body"),
    -- The list of a generator.
    fresh (ex "each [1 | x <- xs]") (At (listOf expr)) (ok "each [1 | x <- <xs>]"),
    fresh
      (ex "each [1 | x <- 1 : xs]")
      (At (listOf expr))
      ( mismatchIn
          "after ':' in the list of a generator"
          "a list of any sort but [Local]"
          xs
      ),
    fresh
      (ex "each [1 | x <- [spread xs]]")
      (At (listOf expr))
      (ok "each [1 | x <- [spread <xs>]]"),
    -- Its loop variable is an Expr.
    fresh
      (ex "each [expand mkVar y | y <- [spread xs]]")
      (At (listOf expr))
      (inArgOf "mkVar" "Var" "'y', a variable of sort Expr"),
    -- At a sort variable: the list itself is a mismatch.
    fresh (ex "expand same xs") inExpr (inArgOf "same" "a" xs),
    fresh (ex "expand listy xs") inExpr (inArgOf "listy" "[a]" xs),
    fresh (ex "expand listy (1 : xs)") inExpr (inArgOf "listy" "[a]" xs),
    fresh (ex "expand lists [xs]") inExpr (inArgOf "lists" "[a]" xs),
    fresh (ex "expand pick 1 xs") inExpr (inSecond "a"),
    fresh (ex "expand pick v xs") inExpr (inSecond "Var"),
    fresh (ex "expand pick e xs") inExpr (forName "xs" exprHole xs),
    fresh (ex "expand pick xs e") inExpr (forName "xs" exprHole xs),
    -- In a spread it waits.
    fresh (ex "expand listy [spread xs]") inExpr (unfixed "listy"),
    fresh (ex "expand listy [1, spread xs]") inExpr (unfixed "listy"),
    fresh (ex "expand same [spread xs]") inExpr (unfixed "same"),
    fresh (ex "expand same (xs, 1)") inExpr (unfixed "same"),
    fresh (ex "expand listy [(xs, 1)]") inExpr (unfixed "listy"),
    fresh (ex "expand same [xs]") inExpr (unfixed "same"),
    fresh (ex "expand listy [spread (1 : xs)]") inExpr (inSpread "[a]" xs),
    accepted
      "expand listy [spread es, spread xs]"
      "expand listy [spread <es>, spread <xs>]",
    accepted
      "expand listy [spread xs, spread es]"
      "expand listy [spread <xs>, spread <es>]",
    accepted "expand listy [spread xs, e]" "expand listy [spread <xs>, <e>]",
    fresh (ex "expand listy [spread es, spread (1 : xs)]") inExpr (afterCons xs),
    fresh (ex "expand listy [spread (1 : xs), spread es]") inExpr (afterCons xs),
    fresh (ex "expand listy [spread tys, spread xs]") inExpr (inSpread typeLists xs),
    fresh (ex "expand listy [spread vars, spread xs]") inExpr (inSpread "[Var]" xs),
    fresh (ex "expand listy [spread xs, spread vars]") inExpr (inSpread "[Var]" xs)
  ]
  where
    fresh = givesWith tc vs ["xs"]
    accepted x y = fresh (ex x) inExpr (ok y)
    unfixed m = "No argument of '" ++ m ++ "' fixes its sort variable 'a'"
    afterCons = mismatchIn "after ':' in the list of a spread" exprTails
    vs =
      [ ("xs", freshListSort),
        ("e", expr),
        ("v", varS),
        ("es", listOf expr),
        ("vars", listOf varS),
        ("tys", listOf tyS)
      ]
    tysFound = "'tys', a variable of sort [Ty]"
    xs = "'xs', a placeholder of sort [Local]"
    inExpr = Outermost UseInExpression
    inSecond e = mismatchIn "in the second argument of 'pick'" e xs

-- | A fresh name, @x@. Only an expression takes it.
freshNameTests :: Toolchain -> [Test]
freshNameTests tc =
  [ name (ex "x") (At expr) (ok "<x>"),
    name (ex "\\y -> x") (At expr) (ok "{e: \\ y -> Hole%0 | Hole%0 = <x>}"),
    name (ex "f x") (At expr) (ok "f <x>"),
    name (ex "1 : x") (At expr) (ok "1 : <x>"),
    name (ex "x") (At tyS) (forName "x" typeHole x),
    name (ex "\\x -> 1") (At expr) (forName "x" "Var or Str" x),
    name (ds "x = 1") (Body ReturnsDecls) (forName "x" "Var" x),
    name (ex "expand x 1") inExpr (forName "x" "Macro (...)" x),
    name (ex "x") (At varS) (inArg "Var" x),
    name (ex "x") (At conS) (inArg "Con" x),
    name (ex "x") (At strS) (inArg "Str" x),
    name (ex "x") (At (listOf expr)) (inArg "[Expr]" x),
    name (ex "x") (At pairS) (inArg "(Expr, Expr)" x),
    name (ex "x") (At desc) (inArg "Desc" x),
    name (ex "[x]") (At (listOf expr)) (ok "[<x>]"),
    -- At a sort variable.
    name (ex "expand same x") inExpr "No argument of 'same' fixes its sort variable 'a'",
    name (ex "expand pick e x") inExpr (ok "expand pick <e> <x>"),
    name (ex "expand pick x e") inExpr (ok "expand pick <x> <e>"),
    name
      (ex "expand pick v x")
      inExpr
      (mismatchIn "in the second argument of 'pick'" "Var" x),
    name (ex "expand pick x v") inExpr (inArgOf "pick" "Var" x),
    name (ex "expand applyPoly x f") inExpr (ok "expand applyPoly <x> f"),
    name (ex "expand applyPoly x mkVar") inExpr (inArgOf "applyPoly" "Var" x),
    name (ex "expand applyPoly x ofTy") inExpr (forName "x" typeHole x),
    name
      (ex "expand listy (each [y | y <- xs])")
      inExpr
      "No argument of 'listy' fixes its sort variable 'a'",
    -- As a loop variable.
    name (ex "each [y | y <- xs]") (At (listOf expr)) (ok "each [<y> | y <- <xs>]"),
    name (ex "each [1 | _ <- xs]") (At (listOf expr)) (ok "each [1 | _ <- <xs>]"),
    name (ex "each [y | y@z <- xs]") (At (listOf expr)) (ok "each [<y> | y@z <- <xs>]"),
    name
      (ex "each [1 | (y, z) <- xs]")
      (At (listOf expr))
      (mismatchIn "in a pattern" "Local" "'(y, z)', a tuple pattern"),
    -- A line hole takes no sort: its own expected line.
    name
      (ds "expand answer")
      (Body ReturnsDecls)
      (inResult "answer" "Decls" "'expand answer', a use of sort Expr")
  ]
  where
    name = givesWith tc vs ["xs"]
    vs = [("x", freshNameSort), ("xs", freshListSort), ("e", expr), ("v", varS)]
    x = "'x', a variable of sort Local"
    inExpr = Outermost UseInExpression

-- | Uses of macros with sort variables.
polymorphicUseTests :: Toolchain -> [Test]
polymorphicUseTests tc =
  [ gives
      tc
      []
      (ex "expand applyPoly (1, 2) swap")
      inExpr
      (ok "expand applyPoly (1, 2) swap"),
    gives
      tc
      []
      (ex "expand applyPoly [1] swap")
      inExpr
      (inArgOf "applyPoly" "(Expr, Expr)" "'[1]', an expression"),
    gives tc [] (ex "expand pair x y") inExpr (ambiguous "pair" "a"),
    gives
      tc
      []
      (ex "expand both x y")
      inExpr
      (ambiguous "both" "a" ++ " | " ++ ambiguous "both" "b"),
    gives tc [] (ex "expand same 1") inExpr (ambiguous "same" "a"),
    gives tc [] (ex "expand listy [1, 2]") inExpr (ambiguous "listy" "a"),
    gives
      tc
      []
      (ex "expand listy [1, expand answer]")
      inExpr
      (ok "expand listy [1, expand answer]"),
    gives tc [("x", expr)] (ex "expand fstP (x, 1)") inExpr (ok "expand fstP (<x>, 1)"),
    gives
      tc
      [("x", expr), ("y", varS)]
      (ex "expand pick x y")
      inExpr
      (ok "expand pick <x> <y>"),
    -- The first term wins.
    gives
      tc
      [("x", expr), ("y", varS)]
      (ex "expand pick y x")
      inExpr
      ( mismatchIn
          "in the second argument of 'pick'"
          "Var"
          "'x', a variable of sort Expr"
      ),
    gives tc [("v", varS)] (ex "expand same v") inExpr (ok "expand same <v>"),
    gives
      tc
      []
      (ex "expand applyPoly foo counter")
      inExpr
      (declsIn "'counter'" "b" "applyPoly"),
    gives
      tc
      []
      (ex "expand same (expand counter foo)")
      inExpr
      (declsIn "'expand counter foo'" "a" "same"),
    -- One message for the term, though it fixes two variables.
    gives tc [] (ex "expand hof dd") inExpr (declsIn "'dd'" "b" "hof"),
    -- A Decls value that loses is checked against the first one.
    gives
      tc
      []
      (ex "expand pick (expand answer) (expand counter foo)")
      inExpr
      (inResult "counter" useHole "'expand counter foo', a use of sort Decls"),
    gives
      tc
      []
      (ex "expand forEach foo counter")
      (Outermost UseAsLine)
      (ok "expand forEach foo counter"),
    gives
      tc
      []
      (ex "expand applyPoly 1 same")
      inExpr
      "The macro 'same' has sort variables, so it cannot be passed by name",
    gives
      tc
      []
      (ex "expand applyPoly 1 toTy")
      inExpr
      (inResult "applyPoly" useHole "'expand applyPoly 1 toTy', a use of sort Ty"),
    gives
      tc
      []
      (ex "expand applyPoly 1 toPair")
      inExpr
      ( mismatchIn
          "in the macro 'toPair', passed by name"
          "Macro (a -> b)"
          "'toPair', a macro of sort Macro (Expr -> Expr -> Expr)"
      ),
    gives
      tc
      []
      (ex "expand listy (expand answer)")
      inExpr
      (inResult "answer" "[a]" "'expand answer', a use of sort Expr"),
    gives
      tc
      []
      (ex "expand listy 1")
      inExpr
      (inArgOf "listy" "[a]" "'1', an expression"),
    gives
      tc
      []
      (ex "expand useMacro f callWith")
      inExpr
      (ok "expand useMacro f callWith"),
    gives
      tc
      []
      (ex "expand useMacro swap callWith")
      inExpr
      ( mismatchIn
          "in the macro 'swap', passed by name"
          "Macro (Expr -> Expr)"
          "'swap', a macro of sort Macro ((Expr, Expr) -> Expr)"
      ),
    -- A macro whose sort conflicts with itself: the first value wins.
    gives
      tc
      []
      (ex "expand withEndo toTy")
      inExpr
      ( mismatchIn
          "in the macro 'toTy', passed by name"
          "Macro (Expr -> Expr)"
          "'toTy', a macro of sort Macro (Expr -> Ty)"
      ),
    gives
      tc
      []
      (ex "expand same (expand skipped 1)")
      inExpr
      (ok "expand same (expand skipped 1)"),
    gives
      tc
      []
      (ex "expand applyPoly 1 skipped")
      inExpr
      (ok "expand applyPoly 1 skipped"),
    -- A clash is reported even when some term was taken as it is.
    gives
      tc
      []
      (ex "expand applyPoly (expand skipped 1) toPair")
      inExpr
      ( mismatchIn
          "in the macro 'toPair', passed by name"
          "Macro (a -> b)"
          "'toPair', a macro of sort Macro (Expr -> Expr -> Expr)"
      ),
    -- A term taken as it is, but every variable fixed: checked as usual.
    gives
      tc
      []
      (ex "expand applyPoly (expand skipped 1) f")
      inExpr
      (ok "expand applyPoly (expand skipped 1) f"),
    gives
      tc
      []
      (ex "expand applyPoly (expand skipped 1) toTy")
      inExpr
      ( inResult
          "applyPoly"
          useHole
          "'expand applyPoly (expand skipped 1) toTy', a use of sort Ty"
      ),
    gives
      tc
      []
      (ex "expand same (expand held 1)")
      inExpr
      "blocked InvolvesSuspended held col 26",
    gives
      tc
      []
      (ex "expand same (expand f 1 2)")
      inExpr
      "'f' takes 1 argument, but is given 2",
    gives
      tc
      []
      (ty "expand applyPoly Int g")
      (Outermost UseInType)
      (ok "expand applyPoly Int g"),
    -- The list of a spread at [a]: the first term wins, then the rule for
    -- spreads at the list's sort.
    gives
      tc
      lists
      (ex "expand listy [spread es, spread vars]")
      inExpr
      (ok "expand listy [spread <es>, spread <vars>]"),
    gives
      tc
      lists
      (ex "expand listy [spread vars, spread es]")
      inExpr
      (inSpread "[Var]" "'es', a variable of sort [Expr]"),
    gives tc lists (ex "expand listy [e, v]") inExpr (ok "expand listy [<e>, <v>]"),
    gives
      tc
      lists
      (ex "expand listy [v, e]")
      inExpr
      (inArgOf "listy" "Var" "'e', a variable of sort Expr"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread tys]")
      inExpr
      (inSpread exprLists "'tys', a variable of sort [Ty]"),
    gives
      tc
      lists
      (ex "expand listy [spread tys, spread cons]")
      inExpr
      (ok "expand listy [spread <tys>, spread <cons>]"),
    gives
      tc
      lists
      (ex "expand listy [spread tys, spread strs]")
      inExpr
      (inSpread typeLists "'strs', a variable of sort [Str]"),
    gives
      tc
      lists
      (ex "expand listy [spread strs, spread vars]")
      inExpr
      (inSpread "[Str]" "'vars', a variable of sort [Var]"),
    gives
      tc
      lists
      (ex "expand listy [1, spread vars]")
      inExpr
      (inArgOf "listy" "Var" "'1', an expression"),
    gives
      tc
      lists
      (ex "expand listy [expand answer, spread vars]")
      inExpr
      (ok "expand listy [expand answer, spread <vars>]"),
    -- A chain, by its tail. The heads are checked only if the tail fits.
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (v : vars)]")
      inExpr
      (ok "expand listy [spread <es>, spread (<v> : <vars>)]"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (1 : vars)]")
      inExpr
      (inSpread "Var" "'1', an expression"),
    gives
      tc
      lists
      (ex "expand listy [spread (v : es)]")
      inExpr
      (ok "expand listy [spread (<v> : <es>)]"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (1 : tys)]")
      inExpr
      (wrongTail "tys"),
    -- A name in a head is looked up once.
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (expand f 1 2 : vars)]")
      inExpr
      ("'f' takes 1 argument, but is given 2"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (expand f 1 2 : tys)]")
      inExpr
      (wrongTail "tys"),
    -- A tail that is not a list: only the tail is reported.
    gives
      tc
      lists
      (ex "[spread (cons : e)]")
      (At (listOf expr))
      (inSpread exprTails "'e', a variable of sort Expr"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (cons : e)]")
      inExpr
      (inSpread exprTails "'e', a variable of sort Expr"),
    gives
      tc
      lists
      (ex "expand listy [spread (v : e)]")
      inExpr
      (inSpread "[a]" "'e', a variable of sort Expr"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (v : expand answer)]")
      inExpr
      (inResult "answer" exprTails "'expand answer', a use of sort Expr"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (cons : expand answer)]")
      inExpr
      (inResult "answer" exprTails "'expand answer', a use of sort Expr"),
    -- A head that returns Decls, under a tail that fixes the variable.
    gives
      tc
      lists
      (ex "expand listy [spread (expand counter foo : vars)]")
      inExpr
      (inResult "counter" "Var" "'expand counter foo', a use of sort Decls"),
    -- Metadata on the list.
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (vars :@ Opt)]")
      inExpr
      (ok "expand listy [spread <es>, spread (<vars> :@ Opt)]"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (v : (vars :@ Opt))]")
      inExpr
      (ok "expand listy [spread <es>, spread (<v> : (<vars> :@ Opt))]"),
    -- Taken as it is.
    gives
      tc
      lists
      (ex "expand listy [spread (expand skipped)]")
      inExpr
      (ok "expand listy [spread (expand skipped)]"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (v : expand skipped)]")
      inExpr
      (ok "expand listy [spread <es>, spread (<v> : (expand skipped))]"),
    -- One error inside the list, once.
    gives
      tc
      lists
      (ex "expand listy [spread (expand f 1 2)]")
      inExpr
      ("'f' takes 1 argument, but is given 2"),
    -- A list written out and a loop.
    gives
      tc
      lists
      (ex "expand listy [spread es, spread [1, spread vars]]")
      inExpr
      (ok "expand listy [spread <es>, spread [1, spread <vars>]]"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (each [w | w <- vars])]")
      inExpr
      (ok "expand listy [spread <es>, spread each [<w> | w <- <vars>]]"),
    -- A use, by its result.
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (expand same vars)]")
      inExpr
      (ok "expand listy [spread <es>, spread (expand same <vars>)]"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread (expand same tys)]")
      inExpr
      (inResult "same" exprTails "'expand same tys', a use of sort [Ty]"),
    -- Not a list.
    gives
      tc
      lists
      (ex "expand listy [spread e]")
      inExpr
      (inSpread "[a]" "'e', a variable of sort Expr"),
    gives
      tc
      lists
      (ex "expand listy [spread es, spread 1]")
      inExpr
      (inSpread exprLists "'1', an expression"),
    -- [a] inside a parameter. A list of anything else is exact.
    gives
      tc
      lists
      (ex "expand listIn ([spread es, spread vars], 1)")
      inExpr
      (ok "expand listIn ([spread <es>, spread <vars>], 1)"),
    gives
      tc
      lists
      (ex "expand listIn ([spread es, spread tys], 1)")
      inExpr
      (inSpread exprLists "'tys', a variable of sort [Ty]"),
    gives
      tc
      [("ess", listOf (listOf expr)), ("vss", listOf (listOf varS))]
      (ex "expand lists [spread ess, spread vss]")
      inExpr
      (inSpread "[[Expr]]" "'vss', a variable of sort [[Var]]"),
    gives
      tc
      [("eps", listOf pairS), ("vps", listOf (Tuple varS expr []))]
      (ex "expand pairs [spread eps, spread vps]")
      inExpr
      (inSpread "[(Expr, Expr)]" "'vps', a variable of sort [(Var, Expr)]"),
    -- A bare variable fixed to a list sort.
    gives
      tc
      lists
      (ex "f (spread (expand pick es [spread vars]))")
      (At expr)
      (ok "f (spread (expand pick <es> [spread <vars>]))")
  ]
  where
    inExpr = Outermost UseInExpression
    lists =
      [ ("e", expr),
        ("v", varS),
        ("es", listOf expr),
        ("vars", listOf varS),
        ("cons", listOf conS),
        ("strs", listOf strS),
        ("tys", listOf tyS)
      ]

-- | Bodies, where the clause's own sort variables are rigid.
rigidTests :: Toolchain -> [Test]
rigidTests tc =
  [ -- The list of a spread at the clause's own sort variable is exact.
    gives
      tc
      [("xs", listOf sortB)]
      (ex "[spread xs]")
      (Body (Returns (listOf sortB)))
      (ok "[spread <xs>]"),
    gives
      tc
      [("xs", listOf sortB), ("vars", listOf varS)]
      (ex "[spread xs, spread vars]")
      (Body (Returns (listOf sortB)))
      (inSpread "[b]" "'vars', a variable of sort [Var]"),
    gives
      tc
      [("xs", listOf sortB)]
      (ex "expand listy [spread xs]")
      (Body (Returns expr))
      (ok "expand listy [spread <xs>]"),
    gives
      tc
      [("xs", listOf sortB), ("vars", listOf varS)]
      (ex "expand listy [spread xs, spread vars]")
      (Body (Returns expr))
      (inSpread "[b]" "'vars', a variable of sort [Var]"),
    gives
      tc
      [("x", sortA)]
      (ex "x + 1")
      (Body (Returns expr))
      (forName "x" exprHole "'x', a variable of sort a"),
    gives
      tc
      [("x", sortA)]
      (ex "(x, 1)")
      (Body (Returns (Tuple sortA sortA [])))
      (inBody "a" "'1', an expression"),
    gives tc [("x", sortA)] (ex "x") (Body (Returns sortA)) (ok "<x>"),
    gives
      tc
      [("x", sortA)]
      (ex "expand same x")
      (Body (Returns sortA))
      (ok "expand same <x>"),
    gives
      tc
      [("x", sortA)]
      (ex "expand same x")
      (Body (Returns expr))
      (inResult "same" useHole "'expand same x', a use of sort a"),
    gives
      tc
      [("x", sortA)]
      (ex "expand same x")
      (Body (Returns (listOf expr)))
      (inResult "same" "[Expr]" "'expand same x', a use of sort a"),
    gives
      tc
      [("x", sortA)]
      (ex "expand swap x")
      (Body (Returns expr))
      (inArgOf "swap" "(Expr, Expr)" "'x', a variable of sort a"),
    gives
      tc
      [("k", Macro (macroOf [sortA] sortB)), ("x", sortA)]
      (ex "expand k x")
      (Body (Returns sortB))
      (ok "expand k <x>"),
    gives
      tc
      [("k", Macro (macroOf [sortA] sortB)), ("x", sortA)]
      (ex "expand applyPoly x k")
      (Body (Returns sortB))
      (ok "expand applyPoly <x> <k>"),
    gives
      tc
      [("x", sortA)]
      (ex "expand applyPoly x swap")
      (Body (Returns expr))
      ( mismatchIn
          "in the macro 'swap', passed by name"
          "Macro (a -> Expr)"
          "'swap', a macro of sort Macro ((Expr, Expr) -> Expr)"
      ),
    gives
      tc
      [("x", sortC), ("y", sortD)]
      (ex "expand applyPoly x y")
      (Body (Returns expr))
      ( mismatchIn
          "in the second argument of 'applyPoly'"
          "Macro (c -> b)"
          "'y', a variable of sort d"
      ),
    gives
      tc
      [("k", Macro (decls [varS]))]
      (ex "expand applyPoly foo k")
      (Body (Returns expr))
      (declsIn "'k'" "b" "applyPoly"),
    gives
      tc
      [("x", expr)]
      (ex "expand x 1")
      (Body (Returns expr))
      (forName "x" "Macro (...)" "'x', a variable of sort Expr"),
    -- Values are put in all at once.
    gives
      tc
      [("x", sortB), ("y", sortA)]
      (ex "expand swapAB x y")
      (Body (Returns (Tuple sortA sortB [])))
      (ok "expand swapAB <x> <y>")
  ]
  where
    inBody = mismatchIn "in the body of a clause of 'm'"

-- | Each name is looked up once, in one pass or the other.
lookupTests :: Toolchain -> [Test]
lookupTests tc =
  [ looksUp tc [] "expand applyPoly (expand answer) f" ["answer", "applyPoly", "f"],
    looksUp tc [] "expand same (expand f 1)" ["f", "same"],
    looksUp tc [] "expand useMacro f callWith" ["callWith", "f", "useMacro"],
    looksUp tc [] "expand applyPoly (1, 2) swap" ["applyPoly", "swap"],
    looksUp tc [] "expand applyTo 1 f" ["applyTo", "f"],
    looksUp tc [("k", Macro (macroOf [expr] expr))] "expand k 1" [],
    -- The type after descOf is looked up only when it is written there.
    looksUp
      tc
      []
      "expand outline (expand descOf User)"
      ["descOf", "outline", "type User"],
    looksUp
      tc
      []
      "expand outline (expand descOf (expand conC))"
      ["conC", "descOf", "outline"],
    looksUp tc [("t", conS)] "expand outline (expand descOf t)" ["descOf", "outline"]
  ]

-- | The name after descOf.
descOfTests :: Toolchain -> [Test]
descOfTests tc =
  [ typeNamed "expand descOf User" "ok expand descOf User -> Test.User",
    typeNamed "expand descOf M.User" "ok expand descOf M.User -> Test.User",
    typeNamed "expand descOf (User :@ Opt)" "ok expand descOf (User :@ Opt) -> Test.User",
    typeNamed "expand descOf Later" "ok expand descOf Later, no referent",
    typeNamedWith tc [("t", conS)] "expand descOf t" "ok expand descOf <t>, no referent",
    typeNamed
      "expand descOf Missing"
      "'Missing' is not a type in scope; 'descOf' needs the name of a data type declared in this module",
    typeNamed
      "expand descOf Late"
      "'Late' is not a type in scope here A name written before a Template Haskell splice cannot see 'Late', which is declared after it.",
    typeNamed "expand descOf Amb" "The type name 'Amb' is ambiguous: it could be A.T or B.T",
    typeNamed
      "expand descOf Ext"
      "'Ext' refers to Lib.T, declared in another module; 'descOf' can only describe a data type declared in this module",
    typeNamed
      "expand descOf Param"
      "'descOf' cannot describe 'Param': it has type parameters <no location info>: the declaration of 'Param'",
    typeNamed
      "expand descOf swap"
      (mismatchIn "in the first argument of 'descOf'" "Con" "'swap', a lowercase name"),
    typeNamed "expand descOf" "'descOf' takes 1 argument, but is given 0"
  ]
  where
    typeNamed = typeNamedWith tc []

-- | Check a use of descOf at its result sort, and show the referent of
-- its argument.
typeNamedWith :: Toolchain -> Vars -> String -> String -> Test
typeNamedWith tc vs src want = Test ("check: descOf, " ++ src) $ do
  r <- readText tc vs (ex src)
  pure $ case r of
    Left e -> FailedWith e
    Right (env, t) ->
      let got = case runIdentity (checkTerm env AsExpression InTerm dataDescS t) of
            Signature.Readable x -> outcome id (Signature.Readable x) ++ referentOf x
            v -> outcome id v
       in if got == want then Passed else FailedWith ("got " ++ show got)
  where
    referentOf x = case x.node of
      Use u | [a] <- u.arguments -> case a.node of
        Ident i -> case i.referent of
          Just e ->
            " -> " ++ moduleNameString (moduleName e.home) ++ "." ++ occNameString e.occ
          Nothing -> ", no referent"
        _ -> ", no referent"
      _ -> ", not a use"

-- | Check a use, and compare the names it looks up, sorted.
looksUp :: Toolchain -> Vars -> String -> [String] -> Test
looksUp tc vs src want = Test ("check: names looked up by " ++ src) $ do
  r <- readText tc vs (ex src)
  pure $ case r of
    Left e -> FailedWith e
    Right (env, t) ->
      let counting =
            Env
              { lookups =
                  Lookups
                    { tag = none . env.lookups.tag,
                      constructor = none . env.lookups.constructor,
                      shape = \n e -> none (env.lookups.shape n e)
                    },
                macro = \n -> ([spelling n], runIdentity (macroLookup n)),
                typeName = \n -> (["type " ++ spelling n], runIdentity (typeLookup n)),
                scope = env.scope,
                here = env.here,
                fallible = \_ -> ([], False),
                unused = \_ -> ([], ()),
                localNames = env.localNames,
                shown = env.shown
              }
          (names, _) = checkUse counting UseInExpression t
       in if sort names == want then Passed else FailedWith ("got " ++ show (sort names))
  where
    none x = ([], runIdentity x)
    spelling n = occNameString (rdrNameOcc (unLoc n))

-- | A mismatch in the first argument of a macro.
inArgOf :: String -> String -> String -> String
inArgOf m = mismatchIn ("in the first argument of '" ++ m ++ "'")

-- | A sort variable that nothing fixes.
ambiguous :: String -> String -> String
ambiguous m v = "No argument of '" ++ m ++ "' fixes its sort variable '" ++ v ++ "'"

-- | A term that would make a sort variable Decls.
declsIn :: String -> String -> String -> String
declsIn t v m =
  t
    ++ " returns Decls, but the sort variable '"
    ++ v
    ++ "' of '"
    ++ m
    ++ "' cannot be Decls"

-- | Each verdict: the type, or an error at the place given.
verdictTests :: [Test]
verdictTests =
  [ Test "check: typeVerdict, a local type" . pure $
      case typeVerdict name (IsLocalType user) of
        Right e | e == user -> Passed
        _ -> FailedWith "not the type",
    errorAt "not declared" (TypeNotFound NotDeclared),
    errorAt "after a splice" (TypeNotFound DeclaredAfterSplice),
    errorAt "ambiguous" (TypeAmbiguous user (user :| [])),
    errorAt "not local" (TypeNotLocal user),
    errorAt "unsupported" (TypeUnsupported noSrcSpan HasTypeParameters)
  ]
  where
    name = mkRdrUnqual (mkTcOcc "User")
    user = Entity testModule (mkTcOcc "User")
    here = mkSrcSpan (mkSrcLoc (fsLit "Test.hs") 3 5) (mkSrcLoc (fsLit "Test.hs") 3 9)
    errorAt n v = Test ("check: typeVerdict, " ++ n) . pure $
      case typeVerdict name v of
        Left k | location (k (AtName here)) == here -> Passed
        Left _ -> FailedWith "elsewhere"
        Right _ -> FailedWith "no error"

-- | A name after expand in a type is looked up as a value.
respelling :: Test
respelling =
  Test "check: a macro name in a type is looked up as a value" . pure $
    case (asValue (Unqual (mkTyVarOcc "swap")), asValue (Unqual (mkTcOcc "Swap"))) of
      (Unqual a, Unqual b) | isVarOcc a, isDataOcc b -> Passed
      _ -> FailedWith "wrong namespace"
