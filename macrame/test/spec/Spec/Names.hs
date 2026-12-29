-- | Unit tests of name bindings. Each test parses a clause with GHC's
-- parser, reads its head against made-up sorts, then reads its @where@
-- part, and builds it with made-up arguments.
module Spec.Names
  ( -- * Tests
    namesTests,
  )
where

import Data.Foldable (toList)
import Data.Functor.Identity (Identity, runIdentity)
import Data.List (intercalate, isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import GHC.Builtin.Types (tupleDataCon)
import GHC.Core.DataCon (dataConName)
import GHC.Data.FastString (LexicalFastString (..), fsLit, unpackFS)
import GHC.Hs (HsModule (..))
import GHC.Types.Basic (Boxity (..))
import GHC.Types.Name.Occurrence (mkDataOcc, mkVarOcc, occNameString)
import GHC.Types.Name.Reader (RdrName (..), mkRdrQual, mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc
  ( SrcSpan (..),
    noSrcSpan,
    srcSpanStartCol,
    srcSpanStartLine,
    unLoc,
  )
import GHC.Unit.Module (mkModuleName)
import GHC.Utils.Outputable (defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Clause
  ( Collection (..),
    Definition (..),
    Equation (..),
    Group (..),
    Status (..),
    bodySpellingsOutsideLoopLets,
    collect,
  )
import Macrame.Internal.Diagnostic
  ( Diagnostic,
    Expansion (..),
    Frame (..),
    Global (..),
    NameCase (..),
    NameProblem (..),
    Shown (..),
    location,
  )
import Macrame.Internal.Hygiene (FreshCount (..))
import Macrame.Internal.Match (Bindings)
import Macrame.Internal.Names
  ( BindingValue (..),
    Built (..),
    ClauseNames (..),
    ComputedName (..),
    NameBinding (..),
    NameExpr (..),
    NameFailure (..),
    NameForm (..),
    PlaceholderKind (..),
    PlaceholderUse (..),
    buildNames,
    capitalize,
    nameBindings,
    nameProblem,
    readClauseNames,
    uncapitalize,
    unusedParameters,
  )
import Macrame.Internal.Pattern (Head (..), Position (..), readHead)
import Macrame.Internal.Pattern qualified as Pattern
import Macrame.Internal.Report (message)
import Macrame.Internal.Signature (Verdict (..))
import Macrame.Internal.Sort (Sort)
import Macrame.Internal.Term
  ( IdentSource (..),
    Identifier (..),
    Literal (..),
    LiteralValue (..),
    Meaning (..),
    Node (..),
    Piece (..),
    Term (..),
  )
import Spec.Parse (parseModuleText)
import Spec.Pattern
  ( conS,
    expr,
    field,
    listOf,
    lookups,
    macroSort,
    sortVariable,
    strS,
    tagRef,
    varS,
  )
import Spec.Session (Toolchain)
import Spec.Term (baseExtensions, testModule)
import Spec.Test (Test (..), Verdict (..))

-- Reading

-- | A clause read: its head and its equation.
data Clause = Clause {hd :: Head, equation :: Equation}

-- | Read the first clause of some lines, written from line 2, against
-- some sorts.
readClause :: Toolchain -> [Sort] -> [String] -> IO (Either String Clause)
readClause tc sorts ls = do
  let text = unlines ("module Test where" : ls ++ ["m :: Macro"])
  parsed <- parseModuleText tc (baseExtensions ++ ["ImplicitParams"]) text
  pure $ case parsed of
    Nothing -> Left "does not parse"
    Just m -> case [d | Group {status = Checked d} <- (collect m.hsmodDecls).groups] of
      d : _
        | eq :| _ <- d.equations ->
            case runIdentity (readHead headEnv (zipWith Position sorts eq.patterns)) of
              Readable h -> Right Clause {hd = h, equation = eq}
              _ -> Left "the head does not read"
      [] -> Left "no clause"

-- | What reading heads needs.
headEnv :: Pattern.Env Identity
headEnv = Pattern.Env {lookups, here = testModule, shown = Shown . ppr}

-- | A diagnostic as @line:col message@.
described :: Diagnostic -> String
described d = place (location d) ++ " " ++ oneLine d
  where
    place s = case s of
      RealSrcSpan r _ -> show (srcSpanStartLine r) ++ ":" ++ show (srcSpanStartCol r)
      UnhelpfulSpan _ -> "?"

-- | A diagnostic on one line, without its prefix.
oneLine :: Diagnostic -> String
oneLine d = drop (length prefix) (unwords (words rendered))
  where
    prefix = "[Macrame] "
    rendered = showSDocOneLine defaultSDocContext (message d)

-- | A binding as @p Kind use = expression@, or @xs fresh = variable@.
showBinding :: NameBinding -> String
showBinding b = case b.value of
  Computed c ->
    unwords [name b.placeholder, kind c, use c, "=", showExpr c.expression]
  FreshList n -> unwords [name b.placeholder, "fresh", "=", name n]
  where
    name n = occNameString (rdrNameOcc (unLoc n))
    kind c = case c.kind of
      NamePlaceholder Lowercase -> "Var"
      NamePlaceholder Uppercase -> "Con"
      StringPlaceholder -> "Str"
    use c = case c.use of
      UsedInBody -> "body"
      OnlyInBindings -> "bindings"

showExpr :: NameExpr -> String
showExpr e = case e.form of
  Text s -> show (unpackFS s)
  FromVariable n -> "var:" ++ occNameString (rdrNameOcc (unLoc n))
  FromPlaceholder n -> "ph:" ++ occNameString (rdrNameOcc (unLoc n))
  Append a b -> "(" ++ showExpr a ++ " ++ " ++ showExpr b ++ ")"
  Capitalize x -> "cap(" ++ showExpr x ++ ")"
  Uncapitalize x -> "uncap(" ++ showExpr x ++ ")"
  DropPrefix p x -> "drop(" ++ showExpr p ++ ", " ++ showExpr x ++ ")"

namesTest :: String -> IO (Either String ()) -> Test
namesTest n act = Test ("names: " ++ n) (either FailedWith (const Passed) <$> act)

-- | The names read, in order.
reads' :: Toolchain -> String -> [Sort] -> [String] -> [String] -> Test
reads' tc n sorts ls want = namesTest n $ do
  r <- readClause tc sorts ls
  pure $
    r >>= \c -> case readClauseNames c.hd.variables c.equation of
      Right cn ->
        let got = map showBinding (nameBindings cn.bindings)
         in if got == want then Right () else Left ("got " ++ show got)
      Left ds -> Left ("failed: " ++ show (map described (toList ds)))

-- | The errors of reading.
fails :: Toolchain -> String -> [Sort] -> [String] -> [String] -> Test
fails tc n sorts ls want = namesTest n $ do
  r <- readClause tc sorts ls
  pure $
    r >>= \c -> case readClauseNames c.hd.variables c.equation of
      Right cn -> Left ("read: " ++ show (map showBinding (nameBindings cn.bindings)))
      Left ds ->
        let got = map described (toList ds)
         in if got == want then Right () else Left ("got " ++ show got)

-- Building

-- | An unqualified name, as an argument.
ident :: String -> Term
ident s = identTerm (mkRdrUnqual (if isUpperStart s then mkDataOcc s else mkVarOcc s))
  where
    isUpperStart x = take 1 x `elem` map pure ['A' .. 'Z']

identTerm :: RdrName -> Term
identTerm r =
  Term
    { at = noSrcSpan,
      metadata = [],
      node =
        Ident
          Identifier
            { name = r,
              at = noSrcSpan,
              writtenIn = testModule,
              referent = Nothing,
              from = FromClause,
              meaning = NotLookedUp
            }
    }

-- | @(,)@, as the reader gives it: an exact name.
pairCon :: Term
pairCon = identTerm (Exact (dataConName (tupleDataCon Boxed 2)))

-- | A string, as an argument.
str :: String -> Term
str s =
  Term
    { at = noSrcSpan,
      metadata = [],
      node = Lit Literal {written = fsLit (show s), value = StringLit (fsLit s)}
    }

-- | What a placeholder's term gives, as text.
built :: Term -> String
built t = case t.node of
  Ident i -> occNameString (rdrNameOcc i.name)
  Lit l | StringLit s <- l.value -> show (unpackFS s)
  List ts -> "[" ++ intercalate ", " (map built ts) ++ "]"
  _ -> "?"

-- | A failure as @line:col quoted | message@.
failed :: NameFailure -> String
failed f = place f.at ++ " " ++ oneLine (f.report expansion)
  where
    place s = case s of
      RealSrcSpan r _ -> show (srcSpanStartLine r) ++ ":" ++ show (srcSpanStartCol r)
      UnhelpfulSpan _ -> "?"
    m = mkVarOcc "m"
    expansion =
      Expansion
        { line = Nothing,
          inner = [],
          use = Frame {macro = Global (mkModuleName "Test") m, at = noSrcSpan}
        }

-- | What building the names of a clause gives: the placeholders' values,
-- and the number of the next fresh name.
data Values = Values {names :: [String], next :: Int}

-- | Build the names of a clause with these arguments, fresh names
-- numbered from here.
evaluated ::
  Toolchain ->
  [Sort] ->
  [String] ->
  Int ->
  [(String, Term)] ->
  IO (Either String (Either NameFailure Values))
evaluated tc sorts ls start args = do
  r <- readClause tc sorts ls
  pure $
    r >>= \c -> case readClauseNames c.hd.variables c.equation of
      Left ds -> Left ("failed: " ++ show (map described (toList ds)))
      Right cn ->
        let b :: Bindings
            b = Map.fromList [(LexicalFastString (fsLit v), t) | (v, t) <- args]
            placeholders = [unLoc nb.placeholder | nb <- nameBindings cn.bindings]
            spelled p = occNameString (rdrNameOcc p)
            key p = LexicalFastString (fsLit (spelled p))
            value b' p = maybe "?" built (Map.lookup (key p) b')
            values r' =
              Values
                { names =
                    [spelled p ++ "=" ++ value r'.bindings p | p <- placeholders],
                  next = case r'.next of FreshCount i -> i
                }
            from = FreshCount start
         in Right (values <$> buildNames testModule noSrcSpan from b cn.bindings)

-- | Build the names of a clause with these arguments, and compare the
-- placeholders' values, or the failure (only its start: the chain
-- follows).
builds ::
  Toolchain ->
  String ->
  [Sort] ->
  [String] ->
  [(String, Term)] ->
  Either String [String] ->
  Test
builds tc n sorts ls args want = namesTest n $ do
  r <- evaluated tc sorts ls 1 args
  pure $
    r >>= \v -> case (v, want) of
      (Right vs, Right w)
        | vs.names == w -> Right ()
        | otherwise -> Left ("got " ++ show vs.names)
      (Left f, Left w)
        | w `isInfixOf` failed f -> Right ()
        | otherwise -> Left ("got " ++ failed f)
      (Right _, Left _) -> Left "built"
      (Left f, Right _) -> Left ("got " ++ failed f)

-- | Build the names of a clause, fresh names numbered from here, and
-- compare the placeholders' values and the next number.
buildsFresh ::
  Toolchain ->
  String ->
  [Sort] ->
  [String] ->
  Int ->
  [(String, Term)] ->
  [String] ->
  Int ->
  Test
buildsFresh tc n sorts ls start args wantNames wantNext = namesTest n $ do
  r <- evaluated tc sorts ls start args
  pure $
    r >>= \v -> case v of
      Right vs
        | vs.names == wantNames, vs.next == wantNext -> Right ()
        | otherwise -> Left ("got " ++ show vs.names ++ ", next " ++ show vs.next)
      Left f -> Left ("got " ++ failed f)

-- | The unused parameters of a clause.
unused :: Toolchain -> String -> [Sort] -> [String] -> [String] -> Test
unused tc n sorts ls want = namesTest n $ do
  r <- readClause tc sorts ls
  pure $
    r >>= \c -> case readClauseNames c.hd.variables c.equation of
      Left ds -> Left ("failed: " ++ show (map described (toList ds)))
      Right cn ->
        let got =
              map
                described
                (unusedParameters c.hd.occurrences cn.bindings c.equation.body)
         in if got == want then Right () else Left ("got " ++ show got)

-- Tests

-- | All name binding tests.
namesTests :: Toolchain -> [Test]
namesTests tc =
  readingTests tc
    ++ errorTests tc
    ++ buildTests tc
    ++ freshReadingTests tc
    ++ freshErrorTests tc
    ++ freshBuildTests tc
    ++ textTests
    ++ problemTests
    ++ unusedTests tc
    ++ loopTests tc

-- | The lets of loops: a placeholder of the where part spelled only
-- there is used only by other bindings.
loopTests :: Toolchain -> [Test]
loopTests tc =
  [ reads'
      tc
      "a placeholder used only in a loop's let"
      [listOf varS]
      ["macro m vs = each [n | v <- vs, let n = p ++ v]", "  where", "    p = \"x\""]
      ["p Var bindings = \"x\""],
    reads'
      tc
      "a placeholder used in a loop's code"
      [listOf varS]
      ["macro m vs = each [p | v <- vs, let n = v]", "  where", "    p = \"x\""]
      ["p Var body = \"x\""],
    namesTest "spellings outside the lets of loops" $ do
      r <- readClause tc [listOf varS] ["macro m vs = each [n | v <- vs, let n = p ++ v]"]
      pure $
        r >>= \c ->
          let spelled = bodySpellingsOutsideLoopLets c.equation.body
              got = [unpackFS fs | LexicalFastString fs <- Set.toList spelled]
           in if got == ["n", "v", "vs"] then Right () else Left ("got " ++ show got)
  ]

readingTests :: Toolchain -> [Test]
readingTests tc =
  [ reads'
      tc
      "every form"
      [varS, strS]
      [ "macro m x s = (a, b, c, d, e)",
        "  where",
        "    a = \"t\" ++ x",
        "    b = capitalize (s)",
        "    c = uncapitalize a",
        "    d = dropPrefix \"g\" x",
        "    e = a ++ b ++ c"
      ]
      [ "a Var body = (\"t\" ++ var:x)",
        "b Var body = cap(var:s)",
        "c Var body = uncap(ph:a)",
        "d Var body = drop(\"g\", var:x)",
        "e Var body = ((ph:a ++ ph:b) ++ ph:c)"
      ],
    reads'
      tc
      "show at the top"
      [varS]
      ["macro m x = (k, l)", "  where", "    k = show x", "    l = (show (capitalize x))"]
      ["k Str body = var:x", "l Str body = cap(var:x)"],
    reads'
      tc
      "an uppercase operand"
      [conS]
      ["macro m T = (a, B)", "  where", "    a = uncapitalize T", "    B = \"Has\" ++ T"]
      ["a Var body = uncap(var:T)", "B Con body = (\"Has\" ++ var:T)"],
    reads'
      tc
      "evaluation order"
      [varS]
      ["macro m x = a", "  where", "    a = b", "    b = \"x\""]
      ["b Var bindings = \"x\"", "a Var body = ph:b"],
    reads'
      tc
      "a chain of three written in reverse"
      [varS]
      ["macro m x = a", "  where", "    a = b ++ x", "    b = c", "    c = \"c\""]
      ["c Var bindings = \"c\"", "b Var bindings = ph:c", "a Var body = (ph:b ++ var:x)"],
    reads'
      tc
      "used in the body or only in bindings"
      [varS]
      ["macro m x = p", "  where", "    p = q", "    q = x"]
      ["q Var bindings = var:x", "p Var body = ph:q"],
    reads' tc "no where part" [varS] ["macro m x = x"] []
  ]

errorTests :: Toolchain -> [Test]
errorTests tc =
  [ fails
      tc
      "show below the top"
      [varS]
      ["macro m x = p", "  where p = \"a\" ++ show x"]
      ["3:20 " ++ showTop],
    fails
      tc
      "an uppercase string placeholder"
      [varS]
      ["macro m x = P", "  where P = show x"]
      ["3:9 The string placeholder 'P' must be lowercase"],
    fails
      tc
      "an item of the wrong shape, among other errors"
      [varS]
      ["macro m x = p", "  where", "    p :: String", "    p = nmae", "    x = \"a\""]
      [ "4:5 " ++ form,
        "5:9 " ++ form,
        "6:5 'x' is bound twice Test.hs:2:9: head variable Test.hs:6:5: name binding"
      ],
    fails
      tc
      "an uppercase string placeholder, among other errors"
      [varS]
      ["macro m x = P", "  where", "    P = show x", "    q :: String"]
      ["4:5 The string placeholder 'P' must be lowercase", "5:5 " ++ form],
    fails
      tc
      "a malformed binding used by another"
      [varS]
      ["macro m x = q", "  where", "    p y = \"a\"", "    q = p ++ x"]
      ["4:5 " ++ form],
    fails
      tc
      "an implicit parameter"
      [varS]
      ["macro m x = x", "  where ?y = \"a\""]
      ["3:9 " ++ form],
    fails
      tc
      "an unknown name"
      [varS]
      ["macro m x = p", "  where p = nmae"]
      ["3:13 " ++ form],
    fails
      tc
      "a placeholder named spread"
      [varS]
      ["macro m x = 1", "  where spread = x"]
      ["3:9 'spread' is reserved and cannot be bound in a macro clause"],
    fails
      tc
      "a placeholder named Spread"
      [conS]
      ["macro m x = 1", "  where Spread = x"]
      ["3:9 'Spread' is reserved and cannot be bound in a macro clause"],
    fails
      tc
      "spread as an operand"
      [varS]
      ["macro m x = p", "  where p = spread ++ x"]
      [ "3:13 'spread' is reserved and cannot be used as an ordinary name in a macro "
          ++ "clause"
      ],
    fails
      tc
      "a qualified name"
      [varS]
      ["macro m x = p", "  where p = M.x"]
      ["3:13 " ++ form],
    fails
      tc
      "an operand of sort Expr"
      [expr]
      ["macro m e = p", "  where p = e"]
      ["3:13 " ++ operand "e" "Expr"],
    fails
      tc
      "an operand of sort Macro (...)"
      [macroSort]
      ["macro m f = p", "  where p = f"]
      ["3:13 " ++ operand "f" "Macro (Expr -> Expr)"],
    fails
      tc
      "an operand of a sort variable"
      [sortVariable]
      ["macro m v = p", "  where p = v"]
      ["3:13 " ++ operand "v" "a"],
    fails
      tc
      "a signature"
      [varS]
      ["macro m x = p", "  where", "    p :: String", "    p = x"]
      ["4:5 " ++ form],
    fails tc "arguments" [varS] ["macro m x = x", "  where f a = x"] ["3:9 " ++ form],
    fails tc "a guard" [varS] ["macro m x = p", "  where p | True = x"] ["3:9 " ++ form],
    fails
      tc
      "a pattern binding"
      [varS]
      ["macro m x = a", "  where (a, b) = (x, x)"]
      ["3:9 " ++ form],
    fails
      tc
      "a nested where"
      [varS]
      ["macro m x = p", "  where", "    p = q", "      where q = x"]
      ["4:5 " ++ form],
    fails
      tc
      "a strictness mark"
      [varS]
      ["macro m x = p", "  where !p = x"]
      ["3:9 " ++ form],
    fails tc "an operator" [varS] ["macro m x = x", "  where (+++) = x"] ["3:9 " ++ form],
    fails
      tc
      "a self-cycle"
      [varS]
      ["macro m x = p", "  where p = p ++ \"a\""]
      ["3:9 The name binding of 'p' depends on itself"],
    fails
      tc
      "a two-name cycle, names in source order"
      [varS]
      ["macro m x = p", "  where", "    p = q", "    q = capitalize p"]
      ["4:5 The name bindings of 'p' and 'q' depend on each other in a cycle"],
    fails
      tc
      "two placeholders with one name"
      [varS]
      ["macro m x = p", "  where", "    p = x", "    p = \"b\""]
      ["5:5 'p' is bound twice Test.hs:4:5: first binding Test.hs:5:5: second binding"],
    fails
      tc
      "a placeholder named like a head variable"
      [varS]
      ["macro m x = x", "  where x = \"a\""]
      ["3:9 'x' is bound twice Test.hs:2:9: head variable Test.hs:3:9: name binding"],
    fails
      tc
      "an uppercase placeholder named like a head variable"
      [conS]
      ["macro m T = T", "  where T = \"A\""]
      ["3:9 'T' is bound twice Test.hs:2:9: head variable Test.hs:3:9: name binding"],
    fails
      tc
      "every form error, then no cycle check"
      [varS]
      ["macro m x = p", "  where", "    p = p", "    q = nmae", "    r = capitalize x x"]
      ["5:9 " ++ form, "6:9 " ++ form]
  ]
  where
    form = "A name binding must have the form 'Placeholder = name expression'"
    showTop = "'show' can only stand at the top of a name binding"
    operand v s =
      "Wrong sort in an operand of a name expression expected: Var, Con or Str found: '"
        ++ v
        ++ "', a variable of sort "
        ++ s

buildTests :: Toolchain -> [Test]
buildTests tc =
  [ builds
      tc
      "getter"
      [varS]
      getterM
      [("x", ident "size")]
      (Right ["p=getSize"]),
    builds
      tc
      "++ and a string placeholder"
      [varS]
      ["macro m x = (p, l)", "  where", "    p = x ++ \"Field\"", "    l = show p"]
      [("x", ident "size")]
      (Right ["p=sizeField", "l=\"sizeField\""]),
    builds tc "capitalize \"\"" [strS] (capM "capitalize") [("s", str "")] (Right ["p="]),
    builds
      tc
      "capitalize \"_x\""
      [strS]
      (capM "capitalize")
      [("s", str "_x")]
      (Right ["p=_x"]),
    builds
      tc
      "capitalize \"1a\""
      [strS]
      (capM "capitalize")
      [("s", str "1a")]
      (Right ["p=1a"]),
    builds
      tc
      "capitalize \"ünï\""
      [strS]
      (capM "capitalize")
      [("s", str "ünï")]
      (Right ["p=Ünï"]),
    builds
      tc
      "uncapitalize \"\""
      [strS]
      (capM "uncapitalize")
      [("s", str "")]
      (Right ["p="]),
    builds
      tc
      "uncapitalize \"_x\""
      [strS]
      (capM "uncapitalize")
      [("s", str "_x")]
      (Right ["p=_x"]),
    builds
      tc
      "uncapitalize \"1a\""
      [strS]
      (capM "uncapitalize")
      [("s", str "1a")]
      (Right ["p=1a"]),
    builds
      tc
      "uncapitalize \"URL\""
      [strS]
      (capM "uncapitalize")
      [("s", str "URL")]
      (Right ["p=uRL"]),
    builds tc "dropPrefix" [varS] dropM [("x", ident "userName")] (Right ["p=name"]),
    builds
      tc
      "dropPrefix failing"
      [varS]
      dropM
      [("x", ident "accountId")]
      (Left "3:27 The name 'accountId' does not start with \"user\""),
    builds
      tc
      "a variable bound to a string"
      [strS]
      (capM "capitalize")
      [("s", str "abc")]
      (Right ["p=Abc"]),
    builds
      tc
      "a variable bound to a qualified name"
      [varS]
      getterM
      [("x", identTerm (mkRdrQual (mkModuleName "M") (mkVarOcc "size")))]
      (Left ("3:33 'M.size' is a binder or part of a name expression, " ++ unqualified)),
    builds
      tc
      "a variable with metadata"
      [varS]
      getterM
      [("x", (ident "size") {metadata = [tagged]})]
      (Right ["p=getSize"]),
    builds
      tc
      "a placeholder used only in bindings holds \"type\""
      [varS]
      ["macro m x = P", "  where", "    k = \"type\"", "    P = capitalize k ++ x"]
      [("x", ident "Name")]
      (Right ["k=type", "P=TypeName"]),
    builds
      tc
      "a placeholder used in the body is checked"
      [strS]
      ["macro m s = p", "  where p = s"]
      [("s", str "type")]
      (Left "3:9 The placeholder 'p' gives \"type\", which is reserved"),
    builds
      tc
      "a placeholder of the wrong case"
      [strS]
      ["macro m s = P", "  where P = s"]
      [("s", str "size")]
      (Left "3:9 The placeholder 'P' gives \"size\", but it must give an uppercase name"),
    builds
      tc
      "a built-in name in a used placeholder"
      [conS]
      ["macro m c = P", "  where P = c"]
      [("c", pairCon)]
      (Left "3:9 The placeholder 'P' gives \"(,)\", which is not a valid name"),
    builds
      tc
      "a built-in name in a string placeholder"
      [conS]
      ["macro m c = k", "  where k = show c"]
      [("c", pairCon)]
      (Right ["k=\"(,)\""])
  ]
  where
    getterM = ["macro m x = p", "  where p = \"get\" ++ capitalize x"]
    -- Used only in bindings, so any text goes.
    capM w = ["macro m s = 1", "  where p = " ++ w ++ " s"]
    dropM = ["macro m x = p", "  where p = uncapitalize (dropPrefix \"user\" x)"]
    unqualified = "so it cannot be qualified"
    tagged = Piece {tag = tagRef "Tagged" "Meta", fields = []}

-- Fresh lists

freshReadingTests :: Toolchain -> [Test]
freshReadingTests tc =
  [ reads'
      tc
      "a fresh list"
      [listOf expr]
      ["macro m es = 1", "  where xs = freshLocals es"]
      ["xs fresh = es"],
    reads'
      tc
      "a fresh list, with parentheses"
      [listOf expr]
      ["macro m es = 1", "  where xs = (freshLocals ((es)))"]
      ["xs fresh = es"],
    reads'
      tc
      "a fresh list from a list at a sort variable"
      [listOf sortVariable]
      ["macro m es = 1", "  where xs = freshLocals es"]
      ["xs fresh = es"],
    reads'
      tc
      "freshLocals alone is a head variable of that name"
      [varS]
      ["macro m freshLocals = 1", "  where", "    a = freshLocals", "    b = \"b\" ++ a"]
      ["a Var bindings = var:freshLocals", "b Var bindings = (\"b\" ++ ph:a)"],
    reads'
      tc
      "freshLocals alone is a placeholder of that name"
      [varS]
      ["macro m x = 1", "  where", "    a = freshLocals", "    freshLocals = x"]
      ["freshLocals Var bindings = var:x", "a Var bindings = ph:freshLocals"],
    unused
      tc
      "a head variable used only by a fresh list, and the list unused"
      [listOf expr]
      ["macro m es = 1", "  where xs = freshLocals es"]
      ["3:9 The placeholder 'xs' is not used in its clause"]
  ]

freshErrorTests :: Toolchain -> [Test]
freshErrorTests tc =
  [ wrong "uppercase" ["Xs = freshLocals es"] ["4:5 " ++ uppercase],
    wrong "no operand" ["xs = freshLocals"] ["4:10 " ++ oneOperand],
    wrong "no operand, in parentheses" ["xs = (freshLocals)"] ["4:10 " ++ oneOperand],
    wrong "two operands" ["xs = freshLocals es es"] ["4:10 " ++ oneOperand],
    wrong
      "a loop with no parentheses"
      ["xs = freshLocals each [ y | y <- es ]"]
      ["4:10 " ++ oneOperand],
    wrong "below the top" ["n = \"a\" ++ freshLocals es"] ["4:16 " ++ notAtTop],
    wrong "under show" ["n = show (freshLocals es)"] ["4:15 " ++ notAtTop],
    wrong "alone below the top" ["n = \"a\" ++ freshLocals"] ["4:16 " ++ notAtTop],
    wrong "alone under capitalize" ["n = capitalize freshLocals"] ["4:20 " ++ notAtTop],
    wrong "alone under show" ["n = show freshLocals"] ["4:14 " ++ notAtTop],
    wrong "a placeholder" ["n = \"a\"", "xs = freshLocals n"] ["5:22 " ++ notVariable],
    wrong
      "another fresh list"
      ["xs = freshLocals es", "ys = freshLocals xs"]
      ["5:22 " ++ notVariable],
    wrong "a list written out" ["xs = freshLocals [Int]"] ["4:22 " ++ notVariable],
    wrong "a use" ["xs = freshLocals (expand f es)"] ["4:23 " ++ notVariable],
    wrong "a loop" ["xs = freshLocals (each [ y | y <- es ])"] ["4:23 " ++ notVariable],
    wrong "an unknown name" ["xs = freshLocals nope"] ["4:22 " ++ notVariable],
    wrong "a qualified name" ["xs = freshLocals M.es"] ["4:22 " ++ notVariable],
    wrong
      "the loop word each"
      ["xs = freshLocals each"]
      [ "4:22 'each' is reserved and cannot be used as an ordinary name in a macro "
          ++ "clause"
      ],
    wrong
      "the loop word spread"
      ["xs = freshLocals spread"]
      [ "4:22 'spread' is reserved and cannot be used as an ordinary name in a macro "
          ++ "clause"
      ],
    wrong
      "the loop word Each"
      ["xs = freshLocals Each"]
      [ "4:22 'Each' is reserved and cannot be used as an ordinary name in a macro "
          ++ "clause"
      ],
    wrong
      "the loop word Spread"
      ["xs = freshLocals Spread"]
      [ "4:22 'Spread' is reserved and cannot be used as an ordinary name in a macro "
          ++ "clause"
      ],
    wrong
      "named each"
      ["each = freshLocals es"]
      ["4:5 'each' is reserved and cannot be bound in a macro clause"],
    wrong
      "named spread"
      ["spread = freshLocals es"]
      ["4:5 'spread' is reserved and cannot be bound in a macro clause"],
    wrong
      "named Each"
      ["Each = freshLocals es"]
      ["4:5 'Each' is reserved and cannot be bound in a macro clause"],
    wrong
      "named Spread"
      ["Spread = freshLocals es"]
      ["4:5 'Spread' is reserved and cannot be bound in a macro clause"],
    wrong
      "an operand of sort Expr"
      ["xs = freshLocals e"]
      ["4:22 " ++ notAList "e" "Expr"],
    wrong "a fresh list in ++" (fresh ["n = \"a\" ++ xs"]) ["5:16 " ++ inName],
    wrong "a fresh list under show" (fresh ["n = show xs"]) ["5:14 " ++ inName],
    wrong "a fresh list alone" (fresh ["ys = xs"]) ["5:10 " ++ inName],
    -- One error per mistake.
    wrong
      "a bad operand, the list used by another binding"
      ["xs = freshLocals [Int]", "n = \"a\" ++ xs"]
      ["4:22 " ++ notVariable],
    wrong
      "two operands, the list used by another binding"
      ["xs = freshLocals es es", "n = \"a\" ++ xs"]
      ["4:10 " ++ oneOperand],
    wrong
      "no operand, the list used by another binding"
      ["xs = freshLocals", "n = \"a\" ++ xs"]
      ["4:10 " ++ oneOperand],
    wrong
      "uppercase, the list used by another binding"
      ["Xs = freshLocals es", "n = \"a\" ++ Xs"]
      ["4:5 " ++ uppercase],
    wrong
      "a fresh list, then a name, the name used by another binding"
      ["xs = freshLocals es", "xs = \"a\"", "n = \"a\" ++ xs"]
      ["5:5 " ++ twice "xs"],
    wrong
      "a name, then a fresh list, the name used by another binding"
      ["xs = \"a\"", "xs = freshLocals es", "n = \"a\" ++ xs"]
      ["5:5 " ++ twice "xs"],
    -- Two mistakes in one binding.
    wrong
      "uppercase, with a bad operand"
      ["Xs = freshLocals [Int]"]
      ["4:5 " ++ uppercase, "4:22 " ++ notVariable]
  ]
  where
    wrong n bs =
      fails
        tc
        ("fresh list: " ++ n)
        [listOf expr, expr]
        (["macro m es e = 1", "  where"] ++ map ("    " ++) bs)
    fresh bs = "xs = freshLocals es" : bs
    uppercase = "The fresh list 'Xs' must be lowercase"
    oneOperand =
      "'freshLocals' must be applied to one operand, as in 'xs = freshLocals list'"
    notAtTop = "'freshLocals' can only stand at the top of a name binding"
    notVariable =
      "The operand of 'freshLocals' must be a head variable or a loop variable"
    notAList v s =
      "Wrong sort in the operand of 'freshLocals' expected: a list of any sort found: '"
        ++ v
        ++ "', a variable of sort "
        ++ s
    inName =
      "Wrong sort in an operand of a name expression expected: Var, Con or Str found: "
        ++ "'xs', a placeholder of sort [Local]"
    twice x =
      "'"
        ++ x
        ++ "' is bound twice Test.hs:4:5: first binding Test.hs:5:5: second binding"

freshBuildTests :: Toolchain -> [Test]
freshBuildTests tc =
  [ buildsFresh
      tc
      "a fresh list of three"
      [listOf expr]
      one
      1
      [("es", list 3)]
      ["xs=[_xs%1, _xs%2, _xs%3]"]
      4,
    buildsFresh
      tc
      "a fresh list of none"
      [listOf expr]
      one
      1
      [("es", list 0)]
      ["xs=[]"]
      1,
    buildsFresh
      tc
      "a fresh list numbered on"
      [listOf expr]
      one
      7
      [("es", list 2)]
      ["xs=[_xs%7, _xs%8]"]
      9,
    buildsFresh
      tc
      "two fresh lists from one operand"
      [listOf expr]
      ["macro m es = 1", "  where", "    xs = freshLocals es", "    ys = freshLocals es"]
      1
      [("es", list 2)]
      ["xs=[_xs%1, _xs%2]", "ys=[_ys%3, _ys%4]"]
      5,
    buildsFresh
      tc
      "a fresh list among name expressions"
      [listOf expr, varS]
      [ "macro m es v = 1",
        "  where",
        "    n = \"get\" ++ v",
        "    xs = freshLocals es",
        "    k = show n"
      ]
      1
      [("es", list 2), ("v", ident "a")]
      ["n=geta", "xs=[_xs%1, _xs%2]", "k=\"geta\""]
      3,
    builds
      tc
      "a name that fails after a fresh list"
      [listOf expr, strS]
      ["macro m es s = n", "  where", "    xs = freshLocals es", "    n = s"]
      [("es", list 2), ("s", str "1x")]
      (Left "5:5 The placeholder 'n' gives \"1x\", which is not a valid name")
  ]
  where
    one = ["macro m es = 1", "  where xs = freshLocals es"]
    list :: Int -> Term
    list n =
      Term
        { at = noSrcSpan,
          metadata = [],
          node = List (replicate n (ident "a"))
        }

textTests :: [Test]
textTests =
  [ pure' "capitalize and uncapitalize" $
      map capitalize ["", "_x", "1a", "ünï", "url"] == ["", "_x", "1a", "Ünï", "Url"]
        && map uncapitalize ["", "_x", "1a", "URL"] == ["", "_x", "1a", "uRL"]
  ]

problemTests :: [Test]
problemTests =
  [ pure' "nameProblem: valid" $
      all (isNothing . nameProblem Lowercase) ["foo", "_x", "x'", "each", "pattern"]
        && isNothing (nameProblem Uppercase "Foo"),
    pure' "nameProblem: not valid" $
      all (isNotValid . nameProblem Lowercase) ["", "1a", "foo bar", "foo#", "get-x"],
    pure' "nameProblem: wrong case" $
      isWrongCase Lowercase (nameProblem Lowercase "Size")
        && isWrongCase Uppercase (nameProblem Uppercase "size"),
    pure' "nameProblem: reserved" $
      all
        (\s -> isReserved (nameProblem Lowercase s))
        ["type", "forall", "default", "_", "macro", "expand"]
  ]
  where
    isNotValid p = case p of
      Just NotAValidName -> True
      _ -> False
    isWrongCase c p = case (c, p) of
      (Lowercase, Just (WrongCase Lowercase)) -> True
      (Uppercase, Just (WrongCase Uppercase)) -> True
      _ -> False
    isReserved p = case p of
      Just ReservedWord -> True
      _ -> False

unusedTests :: Toolchain -> [Test]
unusedTests tc =
  [ unused
      tc
      "an unused head variable"
      [expr, expr]
      ["macro m a b = b"]
      ["2:9 " ++ headVar "a"],
    unused tc "_x and _t are silent" [expr, conS] ["macro m _x _t = 1"] [],
    unused
      tc
      "a head variable used only in the where part"
      [varS]
      ["macro m x = p", "  where p = x"]
      [],
    unused
      tc
      "an unused placeholder"
      [varS]
      ["macro m x = x", "  where p = \"a\""]
      ["3:9 The placeholder 'p' is not used in its clause"],
    unused
      tc
      "a placeholder used only in another binding"
      [varS]
      ["macro m x = q", "  where", "    q = r ++ x", "    r = \"c\""]
      [],
    unused
      tc
      "an unused uppercase variable"
      [conS]
      ["macro m T = 1"]
      ["2:9 " ++ headVar "T"],
    unused
      tc
      "a repeated variable is a test, so it is used"
      [expr, expr]
      ["macro m x x = 1"]
      [],
    unused tc "a variable three times" [expr, expr, expr] ["macro m x x x = 1"] [],
    unused
      tc
      "a repeated variable in a nested pattern"
      [listOf expr, expr]
      ["macro m [x] x = 1"]
      [],
    unused tc "a repeated uppercase variable" [conS, conS] ["macro m T T = 1"] [],
    unused
      tc
      "a repeated type variable"
      [field, field]
      ["macro m (a :: t) (b :: t) = a b"]
      [],
    unused
      tc
      "a repeated variable next to an unused one"
      [expr, expr, expr]
      ["macro m x y x = 1"]
      ["2:11 " ++ headVar "y"],
    unused
      tc
      "x and _x are different names"
      [expr, expr]
      ["macro m x _x = 1"]
      ["2:9 " ++ headVar "x"],
    unused
      tc
      "x and _x are different names, x repeated"
      [expr, expr, expr]
      ["macro m x _x x = 1"]
      []
  ]
  where
    headVar v = "The head variable '" ++ v ++ "' is not used in its clause"

pure' :: String -> Bool -> Test
pure' n ok = Test ("names: " ++ n) (pure (if ok then Passed else FailedWith "false"))
