-- | Unit tests of checking terms against sorts. Each test parses a
-- body with GHC's parser, reads it with some head variables, and checks
-- it with made-up macros, tags and shapes.
module Spec.Check
  ( -- * Tests
    checkTests,
  )
where

import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import GHC.Data.FastString (LexicalFastString (..), fsLit)
import GHC.Parser.Annotation (LocatedN)
import GHC.Types.Name.Occurrence
  ( isDataOcc,
    isVarOcc,
    mkTcOcc,
    mkTyVarOcc,
    mkVarOcc,
    occNameString,
  )
import GHC.Types.Name.Reader (RdrName (..), mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc (SrcSpan (..), srcSpanStartCol, unLoc)
import GHC.Utils.Outputable (defaultSDocContext, showSDocOneLine, text)
import Macrame.Internal.Check
  ( Env (..),
    MacroLookup (..),
    UsePlace (..),
    checkBody,
    checkTerm,
    checkUse,
  )
import Macrame.Internal.Clause (Body (..), snippet, wholeBodyQuotation)
import Macrame.Internal.Diagnostic (Argument (..), Diagnostic, Place (..), Shown (..))
import Macrame.Internal.Lookup (asValue)
import Macrame.Internal.Reader (Got (..), readBodyDecls, readBodyExpr, readBodyType)
import Macrame.Internal.Report (message)
import Macrame.Internal.Scope (Entity (..))
import Macrame.Internal.Signature (BlockReason (..), Blocker (..))
import Macrame.Internal.Signature qualified as Signature
import Macrame.Internal.Sort
  ( MacroSort (..),
    Result (..),
    Sort (..),
    SortVariable (..),
  )
import Macrame.Internal.Term (Sorted (..), Term, WrittenAs (..), pprTerm)
import Spec.Body (firstRhs)
import Spec.Parse (parseModuleText)
import Spec.Pattern (conS, desc, expr, field, listOf, lookups, strS, tyS, varS)
import Spec.Session (Toolchain)
import Spec.Term (baseExtensions, moduleNamed, tags, testModule)
import Spec.Test (Test (..), Verdict (..))

-- Sorts

macroOf :: [Sort] -> Sort -> MacroSort
macroOf ps r = MacroSort {parameters = ps, result = Returns r}

pairS :: Sort
pairS = Tuple expr expr []

sortA :: Sort
sortA = Variable (SortVariable (LexicalFastString (fsLit "a")))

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
    ("counter", MacroSort {parameters = [varS], result = ReturnsDecls}),
    ("typeOf", macroOf [Annotated expr tyS] tyS),
    ("f", macroOf [expr] expr),
    ("g", macroOf [tyS] tyS),
    ("k", macroOf [expr] tyS),
    ("same", sameS),
    ("answer", macroOf [] expr),
    ("tyOnly", tyOnlyS),
    ("applyTo", macroOf [expr, Macro (macroOf [expr] expr)] expr)
  ]

-- | Look a macro name up by its spelling.
macroLookup :: LocatedN RdrName -> Identity MacroLookup
macroLookup n = Identity $ case occNameString (rdrNameOcc (unLoc n)) of
  "held" -> MacroHeld (mkVarOcc "held")
  "alias" -> NotMacro
  "amb" -> MacroAmbiguous (other "A") (other "B" :| [])
  "skipped" -> MacroSkipped
  s -> maybe MacroNotInScope IsMacro (lookup s macros)
  where
    other m = Entity (moduleNamed m) (mkVarOcc "swap")

-- Reading

-- | How a body is written.
data Kind = ExprText | TypeText | DeclsText

-- | A body, as text.
data Source = Source {kind :: Kind, text :: String}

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

-- | Read a body, and give the environment to check it in.
readText :: Toolchain -> Vars -> Source -> IO (Either String (Env Identity, Term))
readText tc vs s = do
  let src = moduleText s
      extensions =
        baseExtensions ++ ["TemplateHaskell", "LambdaCase", "ScopedTypeVariables"]
      variables = Map.fromList [(LexicalFastString (fsLit v), srt) | (v, srt) <- vs]
      env =
        Env
          { lookups,
            macro = macroLookup,
            variables,
            shown = \sp d -> Shown (text (snippet (Just src) sp d))
          }
      got r = case runIdentity r of
        Got t -> Right (env, t)
        Rejected e -> Left ("rejected: " ++ show (map render (toList e)))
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
gives tc vs s how want = Test ("check: " ++ s.text ++ " " ++ describeHow) $ do
  r <- readText tc vs s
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

exprHole, typeHole :: String
exprHole = "Expr, Var, Con or Str"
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
    gives tc [] (ex "1") (At sortA) (ok "1"),
    gives tc [] (ex "[1]") (At (listOf sortA)) (ok "[1]"),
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
      (inResult "g" exprHole "'expand g Int', a use of sort Ty"),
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
    gives tc [] (ex "swap") (At (Macro sameS)) (ok "swap"),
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
      (inResult "user" exprHole "'expand user', a use of sort Desc"),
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
      (inResult "counter" exprHole "'expand counter foo', a use of sort Decls"),
    gives
      tc
      []
      (ex "\\y -> expand user")
      (At expr)
      (inResult "user" exprHole "'expand user', a use of sort Desc"),
    gives tc [] (ex "expand macro x") inExpr (ok "expand macro x"),
    gives tc [("k", Macro swapS)] (ex "expand k 1 2") inExpr (ok "expand k 1 2"),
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

-- | A name after expand in a type is looked up as a value.
respelling :: Test
respelling =
  Test "check: a macro name in a type is looked up as a value" . pure $
    case (asValue (Unqual (mkTyVarOcc "swap")), asValue (Unqual (mkTcOcc "Swap"))) of
      (Unqual a, Unqual b) | isVarOcc a, isDataOcc b -> Passed
      _ -> FailedWith "wrong namespace"
