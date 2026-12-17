{-# LANGUAGE MonoLocalBinds #-}

-- | Unit tests of terms: the readers, identity, erasure, size, the
-- printer and the writers. Each test parses a snippet with GHC's
-- parser, as the argument of a use, and reads it with a made-up list
-- of tags.
module Spec.Term
  ( -- * Tests
    termTests,

    -- * Snippets
    Lang (..),
    Snippet (..),
    ex,
    ty,
    with,
    from,
    term,
    tags,
    shown,
    describe,
    testModule,
    binderSpans,
    moduleNamed,
    baseExtensions,
  )
where

import Data.Data (Data, gmapQ, gmapT)
import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (cast, eqT)
import GHC.Data.FastString (fsLit)
import GHC.Hs (GhcPs, HsExpr (..), HsType (..), LHsExpr, Pat (..))
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Types.Name.Occurrence
  ( isDataOcc,
    isVarOcc,
    mkDataOcc,
    mkTcOcc,
    mkVarOcc,
    occNameString,
    varName,
  )
import GHC.Types.Name.Reader (RdrName (..), mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    SrcSpan,
    mkSrcLoc,
    mkSrcSpan,
    noSrcSpan,
    unLoc,
  )
import GHC.Unit.Module (Module, mkModule, mkModuleName, moduleNameString, stringToUnit)
import GHC.Utils.Outputable (Outputable, defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    MalformedMetadata (..),
    MalformedShape (..),
    MetadataProblem (..),
    ShapeProblem (..),
    TagReason (..),
    UnknownTag (..),
  )
import Macrame.Internal.Reader (Got (..), TagLookup (..), readExprUse, readTypeUse)
import Macrame.Internal.Scope (Entity (..))
import Macrame.Internal.Term
  ( Hole (..),
    IdentSource (..),
    Identifier (..),
    Literal (..),
    LiteralValue (..),
    Meaning (..),
    Node (..),
    SiteKind (..),
    Syntax (..),
    Term (..),
    Use (..),
    code,
    erase,
    identical,
    isNegative,
    placeholder,
    pprTerm,
    resolveCode,
    size,
    withHoles,
    withSyntax,
  )
import Macrame.Internal.Uses (isOutermostUse)
import Macrame.Internal.Walk (Event (..), What (..), walk)
import Macrame.Internal.Writer (asOneExpr, writeExpr, writeType)
import Spec.Parse (parseModuleText)
import Spec.Samples (nameOf)
import Spec.Session (Toolchain)
import Spec.Test (Test (..), Verdict (..))

-- | Where a snippet is written.
data Lang = InExpr | InType

-- | A snippet: the argument of a use, in an expression or a type.
data Snippet = Snippet
  { lang :: Lang,
    extensions :: [String],
    -- | The module it is read as written in.
    homeModule :: Module,
    text :: String
  }

ex :: String -> Snippet
ex = Snippet InExpr [] testModule

ty :: String -> Snippet
ty = Snippet InType [] testModule

-- | With more extensions.
with :: [String] -> Snippet -> Snippet
with xs s = s {extensions = xs}

-- | Read as written in another module.
from :: String -> Snippet -> Snippet
from m s = s {homeModule = moduleNamed m}

testModule :: Module
testModule = moduleNamed "Test"

moduleNamed :: String -> Module
moduleNamed = mkModule (stringToUnit "main") . mkModuleName

-- | The extensions every snippet is parsed with.
baseExtensions :: [String]
baseExtensions =
  [ "TypeOperators",
    "DataKinds",
    "ExplicitNamespaces",
    "RequiredTypeArguments",
    "MagicHash",
    "ViewPatterns",
    "TupleSections",
    "ExplicitForAll"
  ]

-- | The snippet as a module: the argument of a use of @m@.
source :: Snippet -> String
source s = "module Test where\n" ++ line ++ "\n"
  where
    line = case s.lang of
      InExpr -> "x = expand m (" ++ s.text ++ ")"
      InType -> "x :: expand m (" ++ s.text ++ ")"

-- | The tags the tests know. A name in another namespace than data is
-- unknown: the reader must hand tags over in the data namespace.
tags :: LocatedN RdrName -> Identity TagLookup
tags n = Identity $ case unLoc n of
  r | not (isDataOcc (rdrNameOcc r)) -> TagRejected TagNotFound
  Unqual o -> byName (occNameString o)
  Qual m o | moduleNameString m == "M" -> byName (occNameString o)
  _ -> TagRejected TagNotFound
  where
    byName s
      | s `elem` ["Opt", "A", "B", "C", "T", "Key", "Default"] = IsTag (con s) meta
      | s == "Just" =
          TagBadShape
            ( MalformedShape
                MkMalformedShape
                  { at = getLocA n,
                    shape = Unqual (mkTcOcc "Maybe"),
                    problem = TypeParameters
                  }
                :| []
            )
      | s == "Amb" = TagAmbiguous (con "Amb") (other :| [])
      | s == "P" = TagRejected TagPatternSynonym
      | s == "DI" = TagRejected TagFamilyInstance
      | otherwise = TagRejected TagNotFound
    con s = Entity testModule (mkDataOcc s)
    other = Entity (moduleNamed "B") (mkDataOcc "Amb")
    meta = Entity testModule (mkTcOcc "Meta")

-- | Read the outermost use of a snippet.
readUse :: Toolchain -> Snippet -> IO (Either String (Got Term))
readUse tc s = do
  parsed <- parseModuleText tc (baseExtensions ++ s.extensions) (source s)
  pure $ case parsed of
    Nothing -> Left "does not parse"
    Just m -> case [e | e <- walk m, isOutermostUse e] of
      e : _ -> case e.what of
        ExprUseEvent u -> Right (runIdentity (readExprUse tags s.homeModule u))
        TypeUseEvent u -> Right (runIdentity (readTypeUse tags s.homeModule u))
        _ -> Left "not a use"
      [] -> Left "no use"

-- | Read the argument of a snippet's use.
term :: Toolchain -> Snippet -> IO (Either String Term)
term tc s = do
  r <- readUse tc s
  pure $
    r >>= \g -> case g of
      Rejected ds -> Left ("rejected: " ++ show (map describe (toList ds)))
      Got t -> case t.node of
        Use u | a : _ <- u.arguments -> Right a
        _ -> Left ("not a use: " ++ shown t)

-- | A diagnostic, with what tells the cases apart.
describe :: Diagnostic -> String
describe d = case d of
  MalformedMetadata p -> case p.problem of
    MixedOperator op -> "MixedOperator " ++ oneLine op
    NotATag -> "NotATag"
  UnknownTag p ->
    "UnknownTag " ++ case p.reason of
      TagNotFound -> "TagNotFound"
      TagPatternSynonym -> "TagPatternSynonym"
      TagFamilyInstance -> "TagFamilyInstance"
  _ -> nameOf d

shown :: Term -> String
shown = showSDocOneLine defaultSDocContext . pprTerm

oneLine :: (Outputable a) => a -> String
oneLine = showSDocOneLine defaultSDocContext . ppr

-- | The constructor of a term's node.
kind :: Term -> String
kind t = case t.node of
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

termTest :: String -> IO (Either String ()) -> Test
termTest n act = Test ("term: " ++ n) (either FailedWith (const Passed) <$> act)

expect :: Bool -> String -> Either String ()
expect ok why = if ok then Right () else Left why

-- | All term tests.
termTests :: Toolchain -> [Test]
termTests tc =
  listTests tc
    ++ applicationTests tc
    ++ metadataTests tc
    ++ tableTests tc
    ++ correspondenceTests tc
    ++ literalTests tc
    ++ otherFormTests tc
    ++ identityTests tc
    ++ holeTests tc
    ++ erasureTests tc
    ++ sizeTests tc
    ++ resolveTests tc
    ++ writerTests tc

-- Builders

printsAs :: Toolchain -> String -> Snippet -> String -> Test
printsAs tc n s want = termTest n $ do
  r <- term tc s
  pure (r >>= \t -> expect (shown t == want) ("got " ++ shown t))

-- | Prints as written, and has this kind.
isA :: Toolchain -> String -> Snippet -> String -> String -> Test
isA tc n s want k = termTest n $ do
  r <- term tc s
  pure $
    r >>= \t ->
      expect (shown t == want && kind t == k) ("got " ++ kind t ++ " " ++ shown t)

same :: Toolchain -> String -> Snippet -> Snippet -> Test
same tc n a b = termTest n $ do
  x <- term tc a
  y <- term tc b
  pure $ do
    t <- x
    u <- y
    expect (identical t u) ("not identical: " ++ shown t ++ " and " ++ shown u)

differ :: Toolchain -> String -> Snippet -> Snippet -> Test
differ tc n a b = termTest n $ do
  x <- term tc a
  y <- term tc b
  pure $ do
    t <- x
    u <- y
    expect (not (identical t u)) ("identical: " ++ shown t ++ " and " ++ shown u)

failsWith :: Toolchain -> String -> Snippet -> [String] -> Test
failsWith tc n s want = termTest n $ do
  r <- readUse tc s
  pure $
    r >>= \g -> case g of
      Rejected ds ->
        let got = map describe (toList ds) in expect (got == want) ("got " ++ show got)
      Got t -> Left ("read as " ++ shown t)

-- Lists

listTests :: Toolchain -> [Test]
listTests tc =
  [ isA tc "[a, b] is a list" (ex "[a, b]") "[a, b]" "List",
    same tc "[a, b] is a : b : []" (ex "[a, b]") (ex "a : b : []"),
    same tc "a : [b] is [a, b]" (ex "a : [b]") (ex "[a, b]"),
    same tc "a : (b : []) is [a, b]" (ex "a : (b : [])") (ex "[a, b]"),
    isA tc "[] is the empty list" (ex "[]") "[]" "List",
    isA tc "x : rest is opaque" (ex "x : rest") "{e: x : rest}" "Code",
    isA tc "p && q : rest is opaque" (ex "p && q : rest") "{e: p && q : rest}" "Code",
    same tc "type: a : b : [] is [a, b]" (ty "a : b : []") (ty "[a, b]"),
    isA tc "type: [a] is a list" (ty "[a]") "[a]" "List",
    isA tc "type: [] is the empty list" (ty "[]") "[]" "List",
    isA tc "type: a : as is opaque" (ty "a : as") "{t: a : as}" "Code",
    isA tc "type: '[a] is opaque" (ty "'[a]") "{t: '[a]}" "Code"
  ]

-- Applications and parentheses

applicationTests :: Toolchain -> [Test]
applicationTests tc =
  [ printsAs tc "(C a) b keeps its parentheses" (ex "(C a) b") "(C a) b",
    printsAs tc "C a b" (ex "C a b") "C a b",
    differ tc "(C a) b is not C a b" (ex "(C a) b") (ex "C a b"),
    same tc "(x) is x" (ex "(x)") (ex "x"),
    same tc "f (x) is f x" (ex "f (x)") (ex "f x"),
    same tc "(C) a b is C a b" (ex "(C) a b") (ex "C a b"),
    printsAs tc "type: (T a) b keeps its parentheses" (ty "(T a) b") "(T a) b",
    differ tc "type: (T a) b is not T a b" (ty "(T a) b") (ty "T a b"),
    same tc "opaque: parentheses around atoms" (ex "\\y -> f (x)") (ex "\\y -> f x"),
    differ tc "opaque: other parentheses count" (ex "(a + b) * c") (ex "a + b * c")
  ]

-- Metadata

metadataTests :: Toolchain -> [Test]
metadataTests tc =
  [ printsAs tc "e :@ A :@ B" (ex "e :@ A :@ B") "e :@ A :@ B",
    printsAs tc "type: e :@ A :@ B" (ty "e :@ A :@ B") "e :@ A :@ B",
    same tc "(e :@ A) :@ B is e :@ A :@ B" (ex "(e :@ A) :@ B") (ex "e :@ A :@ B"),
    same tc "type: (e :@ A) :@ B is e :@ A :@ B" (ty "(e :@ A) :@ B") (ty "e :@ A :@ B"),
    failsWith tc "e :@ (A :@ B)" (ex "e :@ (A :@ B)") ["NotATag"],
    failsWith tc "x :@ y" (ex "x :@ y") ["NotATag"],
    failsWith tc "x :@ 3" (ex "x :@ 3") ["NotATag"],
    failsWith tc "x :@ (a, b)" (ex "x :@ (a, b)") ["NotATag"],
    failsWith tc "x :@ (T a) b" (ex "x :@ (T a) b") ["NotATag"],
    failsWith tc "x :@ _" (ex "x :@ _") ["NotATag"],
    failsWith tc "x :@ (:) a b" (ex "x :@ (:) a b") ["NotATag"],
    failsWith tc "x :@ (,) a b" (ex "x :@ (,) a b") ["NotATag"],
    failsWith tc "type: a :@ b" (ty "a :@ b") ["NotATag"],
    failsWith tc "type: Int :@ 'Opt" (ty "Int :@ 'Opt") ["NotATag"],
    failsWith tc "a :@ T : xs" (ex "a :@ T : xs") ["MixedOperator :"],
    failsWith tc "a + b :@ T" (ex "a + b :@ T") ["MixedOperator +"],
    failsWith tc "type: Int :@ T : xs" (ty "Int :@ T : xs") ["MixedOperator :"],
    printsAs
      tc
      "tags with fields"
      (ex "x :@ Key \"a\" :@ Default (-1)")
      "x :@ Key \"a\" :@ Default (-1)",
    printsAs tc "f :@ Opt :: T" (ex "f :@ Opt :: T") "(f :@ Opt :: T)",
    printsAs tc "(f :: T) :@ Opt" (ex "(f :: T) :@ Opt") "(f :: T) :@ Opt",
    differ tc "where the annotation goes" (ex "f :@ Opt :: T") (ex "(f :: T) :@ Opt"),
    printsAs tc "metadata of a list" (ex "[x :@ A, y] :@ B") "[x :@ A, y] :@ B",
    same tc "a qualified tag" (ex "x :@ Opt") (ex "x :@ M.Opt"),
    printsAs tc "type: a :@ Opt" (ty "a :@ Opt") "a :@ Opt",
    printsAs tc "type: (a :: k) :@ Opt" (ty "(a :: k) :@ Opt") "(a :: k) :@ Opt",
    printsAs tc "type: a tag is a constructor" (ty "Int :@ Key 3") "Int :@ Key 3",
    failsWith tc "an unknown tag" (ex "x :@ Missing") ["UnknownTag TagNotFound"],
    failsWith tc "an ambiguous tag" (ex "x :@ Amb") ["AmbiguousTag"],
    failsWith tc "a pattern synonym tag" (ex "x :@ P") ["UnknownTag TagPatternSynonym"],
    failsWith tc "a family instance tag" (ex "x :@ DI") ["UnknownTag TagFamilyInstance"],
    failsWith tc "a tag whose type is not a shape" (ex "x :@ Just 1") ["MalformedShape"],
    failsWith
      tc
      "two errors in one argument"
      (ex "(x :@ Missing, y :@ z)")
      ["UnknownTag TagNotFound", "NotATag"]
  ]

-- The table of arguments written as types

tableTests :: Toolchain -> [Test]
tableTests tc =
  [ row "T" "T" "Ident",
    row "a" "a" "Ident",
    row "M.T" "M.T" "Ident",
    row "T a b" "T a b" "App",
    row "(a, b)" "(a, b)" "Tuple",
    row "()" "()" "Unit",
    row "[a]" "[a]" "List",
    row "[a, b]" "[a, b]" "List",
    row "a : as" "{t: a : as}" "Code",
    row "a : b : []" "[a, b]" "List",
    row "\"text\"" "\"text\"" "Lit",
    row "3" "3" "Lit",
    row "'c'" "'c'" "Lit",
    row "(a :: k)" "(a :: k)" "Annotated",
    row "a :@ Key \"k\"" "a :@ Key \"k\"" "Ident",
    row "a -> b" "{t: a -> b}" "Code",
    row "forall a. a" "{t: forall a. a}" "Code",
    row "C a => a" "{t: C a => a}" "Code",
    row "'T" "{t: 'T}" "Code",
    row "'[a]" "{t: '[a]}" "Code",
    row "a + b" "{t: a + b}" "Code",
    row "a : b + c" "{t: a : b + c}" "Code"
  ]
  where
    row src want = isA tc ("table: " ++ src) (ty src) want

-- The same term from an expression and from a type

correspondenceTests :: Toolchain -> [Test]
correspondenceTests tc =
  [ both "[a, b]",
    both "(a, b)",
    both "()",
    both "\"s\"",
    both "'c'",
    both "3",
    both "T a b",
    both "(a :: T)",
    both "a :@ Opt",
    differ tc "type Int is not Int" (ex "type Int") (ty "Int")
  ]
  where
    both s = same tc ("expression and type: " ++ s) (ex s) (ty s)

-- Literals

literalTests :: Toolchain -> [Test]
literalTests tc =
  [ isA tc "-1 is a literal" (ex "-1") "-1" "Lit",
    same tc "-1 is - 1" (ex "-1") (ex "- 1"),
    isA tc "NegativeLiterals: -1 is a literal" (negative "-1") "-1" "Lit",
    same tc "NegativeLiterals: -1 is -1" (negative "-1") (ex "-1"),
    same tc "NegativeLiterals: -1 is - 1" (negative "-1") (ex "- 1"),
    termTest "NegativeLiterals: the sign is not written" $ do
      r <- term tc (negative "-1")
      pure $
        r >>= \t -> case t.node of
          Lit l ->
            let w = oneLine l.written
             in expect (isNegative l && w == "1") ("got " ++ w)
          _ -> Left ("got " ++ shown t),
    printsAs tc "NegativeLiterals: arg" (negative "x :@ Default -1") "x :@ Default (-1)",
    isA tc "- x is opaque" (ex "- x") "{e: - x}" "Code",
    isA tc "f -1 is opaque" (ex "f -1") "{e: f - 1}" "Code",
    differ tc "0x10 is not 16" (ex "0x10") (ex "16"),
    differ tc "1.0 is not 1" (ex "1.0") (ex "1"),
    isA tc "OverloadedStrings: a string" overloaded "\"s\"" "Lit",
    same tc "OverloadedStrings: the same string" overloaded (ex "\"s\""),
    isA tc "1# is opaque" (ex "1#") "{e: 1#}" "Code"
  ]
  where
    negative = with ["NegativeLiterals"] . ex
    overloaded = with ["OverloadedStrings"] (ex "\"s\"")

-- Other forms

otherFormTests :: Toolchain -> [Test]
otherFormTests tc =
  [ isA tc "type (Maybe Int)" (ex "type (Maybe Int)") "type (Maybe Int)" "TypeForm",
    isA tc "a nested use" (ex "expand g (expand h x)") "expand g (expand h x)" "Use",
    isA tc "(a,) is opaque" (ex "(a,)") "{e: (a,)}" "Code",
    isA tc "an explicit forall" (ex "e :: forall a. a") "{e: e :: forall a. a}" "Code",
    isA tc "an operator name" (ex "(+)") "(+)" "Ident"
  ]

-- Identity

identityTests :: Toolchain -> [Test]
identityTests tc =
  [ differ tc "Just is not Data.Maybe.Just" (ex "Just") (ex "Data.Maybe.Just"),
    differ tc "a name from two modules" (ex "x") (from "Other" (ex "x")),
    differ tc "code from two modules" (ex "x + 1") (from "Other" (ex "x + 1")),
    same tc "the same code" (ex "a + b") (ex "a + b"),
    differ tc "other code" (ex "a + b") (ex "a + c"),
    differ tc "metadata in another order" (ex "x :@ A :@ B") (ex "x :@ B :@ A"),
    differ tc "metadata counts" (ex "x :@ A") (ex "x")
  ]

-- Holes in opaque code

holeTests :: Toolchain -> [Test]
holeTests tc =
  [ failsWith tc "lambda: unknown tag" (ex "\\y -> y :@ Nope") ["UnknownTag TagNotFound"],
    failsWith tc "lambda: mixed operators" (ex "\\y -> y + z :@ T") ["MixedOperator +"],
    printsAs
      tc
      "a use in a lambda"
      (ex "\\y -> f (expand h (y :@ Opt))")
      "{e: \\ y -> f Hole%0 | Hole%0 = expand h (y :@ Opt)}",
    printsAs tc "an operand" (ex "(a :@ T) + b") "{e: Hole%0 + b | Hole%0 = a :@ T}",
    printsAs
      tc
      "metadata in a type in code"
      (ex "\\y -> (y :: T :@ Opt)")
      "{e: \\ y -> (y :: Hole%0) | Hole%0 = T :@ Opt}",
    printsAs
      tc
      "holes are numbered left to right"
      (ex "\\y -> (expand h y) + (z :@ Opt)")
      "{e: \\ y -> Hole%0 + Hole%1 | Hole%0 = expand h y, Hole%1 = z :@ Opt}",
    same tc "code with the same holes" (ex "\\y -> y :@ Opt") (ex "\\y -> y :@ Opt"),
    differ tc "code with other holes" (ex "\\y -> y :@ Opt") (ex "\\y -> y :@ T"),
    printsAs
      tc
      "a use in a view pattern"
      (ex "\\(expand h x -> v) -> v")
      "{e: \\ (Hole%0 -> v) -> v | Hole%0 = expand h x}",
    -- The parentheses go with the rule (x) = x; the writer puts them
    -- back.
    printsAs tc "a section is not a site" (ex "(:@ T)") "{e: :@ T}",
    printsAs tc "a left section is not a site" (ex "(x :@)") "{e: x :@}",
    isA tc "a prefix (:@) is not a site" (ex "(:@) x T") "(:@) x T" "App",
    -- The placeholder takes the parentheses of $(...) with it.
    printsAs tc "a use in a splice" splice "{e: $Hole%0 | Hole%0 = expand h x}",
    isA tc "a qualified :@ is an operator" (ex "a M.:@ T") "{e: a M.:@ T}" "Code",
    isA tc "type: a qualified :@ is an operator" (ty "a M.:@ T") "{t: a M.:@ T}" "Code",
    isA tc "type: a promoted :@ is an operator" (ty "a ':@ T") "{t: a ':@ T}" "Code"
  ]
  where
    splice = with ["TemplateHaskell"] (ex "$(expand h x)")

-- Erasure

erasureTests :: Toolchain -> [Test]
erasureTests tc =
  [ termTest "erase: nested metadata" $ do
      r <- term tc (ex "[x :@ A, (y, z :@ B)] :@ C")
      pure $
        r >>= \t ->
          let e = shown (erase t) in expect (e == "[x, (y, z)]") ("got " ++ e),
    termTest "erase: metadata in a hole" $ do
      r <- term tc (ex "(a :@ T) + b")
      pure $
        r >>= \t -> do
          let e = erase t
          expect (shown e == "{e: Hole%0 + b | Hole%0 = a}") ("got " ++ shown e)
          case writeExpr e of
            Just w -> expect (oneLine w == "a + b") ("wrote " ++ oneLine w)
            Nothing -> Left "not written"
  ]

-- Size

sizeTests :: Toolchain -> [Test]
sizeTests tc =
  [ sized "a list with metadata" (ex "[a, b :@ T]") 6,
    -- The term, and four expression nodes: the application of the
    -- operator, and three names.
    sized "opaque code" (ex "a + b") 5,
    -- As above, plus the hole a :@ T: the term, the name, the piece.
    sized "opaque code with a hole" (ex "(a :@ T) + b") 8,
    -- The term, the macro name, and x (term and name).
    sized "a use" (ex "expand h x") 4,
    -- The term, and two parts of two each.
    sized "an annotation" (ex "x :: T") 5
  ]
  where
    sized n s want = termTest ("size: " ++ n) $ do
      r <- term tc s
      pure (r >>= \t -> expect (size t == want) ("got " ++ show (size t)))

-- Resolving names in code

-- | Code changed by 'resolveCode': its text and node count stay as
-- written, so it is still identical to the code before.
resolveTests :: Toolchain -> [Test]
resolveTests tc =
  [ resolves "a name" (ex "a + negate b") "a + negate b" 7,
    resolves "a type" (ty "Int -> T") "Int -> T" 4,
    termTest "resolve: the new names are in the tree" $ do
      r <- term tc (ex "a + negate b")
      pure $
        r >>= \t -> case t.node of
          Code c ->
            expect
              (any isOrig (names (toOrig c)) && not (any isOrig (names c)))
              "no original name"
          _ -> Left "not code"
  ]
  where
    resolves n s text count = termTest ("resolve: " ++ n) $ do
      r <- term tc s
      pure $
        r >>= \t -> do
          let t' = case t.node of
                Code c -> t {node = Code (toOrig c)}
                _ -> t
              kept = identical t t' && size t' == size t && codeText t' == Just text
          expect (kept && size t == count) ("got " ++ shown t' ++ ", " ++ show (size t'))
    codeText t = case t.node of
      Code c -> Just c.rendered
      _ -> Nothing
    -- Every unqualified name, made an original name of Lib.
    toOrig = runIdentity . resolveCode (Identity . orig)
    orig :: forall a. (Data a) => a -> a
    orig x = case cast x of
      Just (Unqual o) -> fromMaybe x (cast (Orig (moduleNamed "Lib") o))
      _ -> gmapT orig x
    isOrig r = case r of
      Orig _ _ -> True
      _ -> False
    names c = withSyntax namesIn c.syntax
    namesIn :: (Data a) => a -> [RdrName]
    namesIn x = case cast x of
      Just r -> [r]
      Nothing -> concat (gmapQ namesIn x)

-- Writers

writerTests :: Toolchain -> [Test]
writerTests tc =
  [ writes "[a, b]" "[a, b]",
    writes "(a, b)" "(a, b)",
    writes "()" "()",
    writes "C a b" "C a b",
    writes "(C a) b" "(C a) b",
    writes "e :: T" "(e :: T)",
    -- GHC prints a negation with a space.
    writes "-1" "- 1",
    writes "\"s\"" "\"s\"",
    writes "type (Maybe Int)" "type (Maybe Int)",
    writes "x :@ Opt" "x",
    writesType "[a, b]" "[a, b]",
    writesType "(a, b)" "(a, b)",
    writesType "()" "()",
    writesType "T a b" "T a b",
    writesType "(T a) b" "(T a) b",
    writesType "(a :: k)" "(a :: k)",
    writesType "\"s\"" "\"s\"",
    writesType "a :@ Opt" "a",
    written "a hole filled with a name" (ex "\\y -> f (expand h y)") withX "\\ y -> f x",
    termTest "write: a placeholder as a binder" $ do
      r <- term tc (ex "\\z -> 1")
      pure $
        r >>= \t -> case t.node of
          Code c | ExprSyntax e <- c.syntax -> do
            let hand = code testModule (ExprSyntax (binderToPlaceholder e))
                at hs = writeExpr t {node = Code (hand (map (Hole PatternSite) hs))}
            case at [name "y"] of
              Just w -> expect (oneLine w == "\\ y -> 1") ("wrote " ++ oneLine w)
              Nothing -> Left "not written"
            case at [str] of
              Just w -> expect (oneLine w == "\\ \"s\" -> 1") ("wrote " ++ oneLine w)
              Nothing -> Left "a string not written"
            -- The name goes where the argument was written.
            case at [(name "y") {node = Ident (identAt argAt "y")}] of
              Just w -> expect (binderSpans w == [argAt]) "the name moved"
              Nothing -> Left "not written"
            expect (isNothing' (at [listOf []])) "a list written as a binder"
            expect (isNothing' (at [applied])) "an application written as a binder"
            expect (isNothing' (at [])) "a placeholder with no hole"
          _ -> Left ("got " ++ shown t),
    termTest "write: asOneExpr" $ do
      r1 <- term tc (ex "C a b")
      r2 <- term tc (ex "x")
      pure $ do
        a <- r1
        b <- r2
        expect (fmap oneLine (asOneExpr a) == Just "(C a b)") "C a b"
        expect (fmap oneLine (asOneExpr b) == Just "x") "x",
    termTest "write: a one-element type list" $ do
      r <- term tc (ty "[a]")
      pure $
        r >>= \t -> case fmap unLoc (writeType t) of
          Just HsListTy {} -> Right ()
          w -> Left ("wrote " ++ maybe "nothing" oneLine w),
    termTest "write: names from a type in an expression" $ do
      r1 <- term tc (ty "Maybe")
      r2 <- term tc (ty "a")
      r3 <- term tc (ty "(:+)")
      pure $ do
        a <- r1
        b <- r2
        c <- r3
        expect (exprOcc a isDataOcc) "Maybe"
        expect (exprOcc b isVarOcc) "a"
        expect (exprOcc c isDataOcc) ":+",
    termTest "write: no fractional type literal, no use" $ do
      r1 <- term tc (ex "2.5")
      r2 <- term tc (ex "expand h x")
      pure $ do
        a <- r1
        b <- r2
        expect (isNothing' (writeType a)) "2.5"
        expect (isNothing' (writeType b)) "expand h x"
  ]
  where
    writes s = written ("expression " ++ s) (ex s) writeExpr
    writesType s = written ("type " ++ s) (ty s) writeType
    written :: (Outputable x) => String -> Snippet -> (Term -> Maybe x) -> String -> Test
    written n s w want = termTest ("write: " ++ n) $ do
      r <- term tc s
      pure $
        r >>= \t -> case w t of
          Just x -> expect (spaced (oneLine x) == want) ("wrote " ++ oneLine x)
          Nothing -> Left "not written"
    -- GHC prints a tuple it did not parse with two spaces after each
    -- comma.
    spaced = unwords . words
    name s = Term {at = noSrcSpan, metadata = [], node = Ident (identAt noSrcSpan s)}
    identAt sp s =
      Identifier
        { name = mkRdrUnqual (mkVarOcc s),
          at = sp,
          writtenIn = testModule,
          referent = Nothing,
          from = FromClause,
          meaning = NotLookedUp
        }
    str =
      Term
        { at = noSrcSpan,
          metadata = [],
          node = Lit Literal {written = fsLit "\"s\"", value = StringLit (fsLit "s")}
        }
    applied = Term {at = noSrcSpan, metadata = [], node = App (name "f") (name "y" :| [])}
    argAt = mkSrcSpan (mkSrcLoc (fsLit "A.hs") 3 4) (mkSrcLoc (fsLit "A.hs") 3 5)
    withX t = case t.node of
      Code c -> writeExpr t {node = Code (withHoles [Hole ExprSite (name "x")] c)}
      _ -> Nothing
    listOf xs = Term {at = noSrcSpan, metadata = [], node = List xs}
    isNothing' :: Maybe a -> Bool
    isNothing' = maybe True (const False)
    exprOcc t p = case fmap unLoc (writeExpr t) of
      Just (HsVar _ (L _ r)) -> p (rdrNameOcc r)
      _ -> False

-- | The spans of the pattern variables' names.
binderSpans :: (Data a) => a -> [SrcSpan]
binderSpans x = case cast x of
  Just (p :: Pat GhcPs) | VarPat _ n <- p -> [getLocA n]
  _ -> concat (gmapQ binderSpans x)

-- | Make the variable z a placeholder, everywhere.
binderToPlaceholder :: LHsExpr GhcPs -> LHsExpr GhcPs
binderToPlaceholder = go
  where
    go :: forall a. (Data a) => a -> a
    go x = case eqT @a @RdrName of
      Just Refl
        | Unqual o <- x, occNameString o == "z" -> placeholder 0 varName
        | otherwise -> x
      Nothing -> gmapT go x
