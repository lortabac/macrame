-- | Unit tests of matching: heads read as in "Spec.Pattern", against
-- terms read as in "Spec.Term", or built by hand.
module Spec.Match
  ( -- * Tests
    matchTests,
  )
where

import Data.Map.Strict qualified as Map
import GHC.Data.FastString (LexicalFastString (..), fsLit)
import GHC.Parser.Annotation (noLocA)
import GHC.Types.Name.Occurrence (mkDataOcc, mkVarOcc)
import GHC.Types.Name.Reader (mkRdrQual, mkRdrUnqual)
import GHC.Types.SrcLoc (noSrcSpan)
import GHC.Unit.Module (mkModuleName)
import Macrame.Internal.Match (Bindings, matchHead)
import Macrame.Internal.Pattern (Head (..))
import Macrame.Internal.Signature (Verdict (..))
import Macrame.Internal.Sort (Sort)
import Macrame.Internal.Sort qualified as Sort
import Macrame.Internal.Term
  ( IdentSource (..),
    Identifier (..),
    Meaning (..),
    Node (..),
    Piece (..),
    TagRef (..),
    Term (..),
  )
import Spec.Pattern (conS, desc, expr, listOf, readHeadText, strS, tagRef, tyS, varS)
import Spec.Session (Toolchain)
import Spec.Term (Snippet, ex, shown, term, testModule, ty)
import Spec.Test (Test (..))
import Spec.Test qualified as Spec

-- Running

matchTest :: String -> IO (Either String ()) -> Test
matchTest n act =
  Test ("match: " ++ n) (either Spec.FailedWith (const Spec.Passed) <$> act)

-- | Read a head, and match it against some terms.
matching ::
  Toolchain ->
  [Sort] ->
  String ->
  [IO (Either String Term)] ->
  IO (Either String (Maybe Bindings))
matching tc sorts text args = do
  h <- readHeadText tc [] sorts text
  ts <- sequence args
  pure $ do
    v <- h
    hd <- case v of
      Readable x -> Right x
      _ -> Left "the head does not read"
    terms <- sequence ts
    Right (matchHead hd.patterns terms)

-- | Matches, and binds these variables to terms that print like this.
bindsWith ::
  Toolchain ->
  String ->
  [Sort] ->
  String ->
  [IO (Either String Term)] ->
  [(String, String)] ->
  Test
bindsWith tc n sorts text args want = matchTest n $ do
  r <- matching tc sorts text args
  pure $
    r >>= \m -> case m of
      Nothing -> Left "no match"
      Just b ->
        let got = [(x, shown <$> Map.lookup (key x) b) | (x, _) <- want]
            key = LexicalFastString . fsLit
         in if got == [(x, Just t) | (x, t) <- want]
              then Right ()
              else Left ("got " ++ show got)

-- | Does not match.
failsWith :: Toolchain -> String -> [Sort] -> String -> [IO (Either String Term)] -> Test
failsWith tc n sorts text args = matchTest n $ do
  r <- matching tc sorts text args
  pure $
    r >>= \m -> case m of
      Nothing -> Right ()
      Just b -> Left ("matched: " ++ show [(oneKey k, shown t) | (k, t) <- Map.toList b])
  where
    oneKey (LexicalFastString f) = show f

-- Terms

-- | A snippet, read.
s :: Toolchain -> Snippet -> IO (Either String Term)
s = term

-- | A term built by hand.
hand :: Term -> IO (Either String Term)
hand = pure . Right

plain :: Node -> Term
plain n = Term {at = noSrcSpan, metadata = [], node = n}

ident :: String -> Term
ident = plain . Ident . identifier

identifier :: String -> Identifier
identifier x =
  Identifier
    { name = rdr,
      at = noSrcSpan,
      writtenIn = testModule,
      referent = Nothing,
      from = FromClause,
      meaning = NotLookedUp
    }
  where
    rdr = case x of
      c : _ | c `elem` ['A' .. 'Z'] -> mkRdrUnqual (mkDataOcc x)
      _ -> mkRdrUnqual (mkVarOcc x)

node :: TagRef -> [Term] -> Term
node t fs = plain (Node t fs)

record :: TagRef
record = tagRef "Record" "Desc"

-- Tests

-- | All matching tests.
matchTests :: Toolchain -> [Test]
matchTests tc =
  listTests tc
    ++ testTests tc
    ++ typeTests tc
    ++ tupleTests tc
    ++ annotationTests tc
    ++ shapeTests tc
    ++ metadataTests tc
    ++ repeatedTests tc
    ++ headTests tc

listTests :: Toolchain -> [Test]
listTests tc =
  [ bindsWith
      tc
      "[a, b] vs x : [y]"
      [listOf expr]
      "[a, b]"
      [s tc (ex "x : [y]")]
      [("a", "x"), ("b", "y")],
    bindsWith
      tc
      "(g : gs) vs [p, q, r]"
      [listOf expr]
      "(g : gs)"
      [s tc (ex "[p, q, r]")]
      [("g", "p"), ("gs", "[q, r]")],
    bindsWith tc "[] vs []" [listOf expr] "[]" [s tc (ex "[]")] [],
    failsWith tc "(g : gs) vs []" [listOf expr] "(g : gs)" [s tc (ex "[]")],
    failsWith tc "[a] vs x : rest" [listOf expr] "[a]" [s tc (ex "x : rest")],
    bindsWith
      tc
      "[a, b] vs a type a : b : []"
      [tyS]
      "[a, b]"
      [s tc (ty "x : y : []")]
      [("a", "x"), ("b", "y")],
    bindsWith tc "[p] vs the type [Int]" [tyS] "[p]" [s tc (ty "[Int]")] [("p", "Int")],
    bindsWith
      tc
      "p : ps vs the type [Int, Bool]"
      [tyS]
      "(p : ps)"
      [s tc (ty "[Int, Bool]")]
      [("p", "Int"), ("ps", "[Bool]")]
  ]

testTests :: Toolchain -> [Test]
testTests tc =
  [ bindsWith tc "Just x vs Just 1" [expr] "(Just x)" [s tc (ex "Just 1")] [("x", "1")],
    failsWith
      tc
      "Just x vs Data.Maybe.Just 1"
      [expr]
      "(Just x)"
      [s tc (ex "Data.Maybe.Just 1")],
    failsWith
      tc
      "Data.Maybe.Just x vs Just 1"
      [expr]
      "(Data.Maybe.Just x)"
      [s tc (ex "Just 1")],
    bindsWith tc "Nothing vs Nothing" [expr] "Nothing" [s tc (ex "Nothing")] [],
    failsWith tc "C x y vs (C a) b" [expr] "(C x y)" [s tc (ex "(C a) b")],
    failsWith tc "C x y vs (C :@ A) a b" [expr] "(C x y)" [s tc (ex "(C :@ A) a b")],
    failsWith tc "C x y vs C a" [expr] "(C x y)" [s tc (ex "C a")],
    failsWith tc "2 vs 1 + 1" [expr] "2" [s tc (ex "1 + 1")],
    bindsWith tc "1 vs 1" [expr] "1" [s tc (ex "1")] [],
    failsWith tc "16 vs 0x10" [expr] "16" [s tc (ex "0x10")],
    failsWith tc "1 vs 1.0" [expr] "1" [s tc (ex "1.0")],
    bindsWith tc "-1 vs -1" [expr] "(-1)" [s tc (ex "-1")] [],
    bindsWith tc "-1 vs - 1" [expr] "(-1)" [s tc (ex "- 1")] [],
    failsWith tc "-1 vs 1" [expr] "(-1)" [s tc (ex "1")],
    bindsWith tc "\"s\" at Str" [strS] "\"s\"" [s tc (ex "\"s\"")] [],
    failsWith tc "\"s\" vs \"t\"" [strS] "\"s\"" [s tc (ex "\"t\"")],
    bindsWith tc "'c'" [expr] "'c'" [s tc (ex "'c'")] []
  ]

-- | Tests at Ty, against types.
typeTests :: Toolchain -> [Test]
typeTests tc =
  [ bindsWith
      tc
      "Maybe t vs Maybe Int"
      [tyS]
      "(Maybe t)"
      [s tc (ty "Maybe Int")]
      [("t", "Int")],
    failsWith tc "Maybe t vs Either Int" [tyS] "(Maybe t)" [s tc (ty "Either Int")],
    bindsWith tc "T vs T" [tyS] "T" [s tc (ty "T")] [],
    failsWith tc "T vs U" [tyS] "T" [s tc (ty "U")],
    bindsWith
      tc
      "(a, b) vs (Int, Bool)"
      [tyS]
      "(a, b)"
      [s tc (ty "(Int, Bool)")]
      [("a", "Int"), ("b", "Bool")],
    failsWith
      tc
      "(a, b) vs (Int, Bool, Char)"
      [tyS]
      "(a, b)"
      [s tc (ty "(Int, Bool, Char)")],
    bindsWith tc "() vs ()" [tyS] "()" [s tc (ty "()")] [],
    bindsWith tc "3 vs 3" [tyS] "3" [s tc (ty "3")] [],
    failsWith tc "3 vs 4" [tyS] "3" [s tc (ty "4")],
    bindsWith tc "\"s\" vs \"s\"" [tyS] "\"s\"" [s tc (ty "\"s\"")] []
  ]

tupleTests :: Toolchain -> [Test]
tupleTests tc =
  [ bindsWith
      tc
      "(a, b) vs (1, 2)"
      [expr]
      "(a, b)"
      [s tc (ex "(1, 2)")]
      [("a", "1"), ("b", "2")],
    failsWith tc "(a, b) vs a tuple section" [expr] "(a, b)" [s tc (ex "(1,)")],
    failsWith tc "(a, b) vs (1, 2, 3)" [expr] "(a, b)" [s tc (ex "(1, 2, 3)")],
    bindsWith tc "() vs ()" [expr] "()" [s tc (ex "()")] []
  ]

annotationTests :: Toolchain -> [Test]
annotationTests tc =
  [ bindsWith
      tc
      "(p :: t) vs (e :: Int)"
      [expr]
      "(p :: t)"
      [s tc (ex "e :: Int")]
      [("p", "e"), ("t", "Int")],
    failsWith tc "(p :: t) vs e" [expr] "(p :: t)" [s tc (ex "e")],
    bindsWith
      tc
      "at Var ::: Ty"
      [Sort.Annotated varS tyS]
      "(p :: t)"
      [s tc (ex "x :: Int")]
      [("p", "x"), ("t", "Int")],
    bindsWith
      tc
      "(a :: t) (b :: t), the same type"
      [Sort.Annotated varS tyS, Sort.Annotated varS tyS]
      "(a :: t) (b :: t)"
      [s tc (ex "x :: Int"), s tc (ex "y :: Int")]
      [("a", "x"), ("b", "y"), ("t", "Int")],
    failsWith
      tc
      "(a :: t) (b :: t), other types"
      [Sort.Annotated varS tyS, Sort.Annotated varS tyS]
      "(a :: t) (b :: t)"
      [s tc (ex "x :: Int"), s tc (ex "y :: Bool")]
  ]

shapeTests :: Toolchain -> [Test]
shapeTests tc =
  [ bindsWith
      tc
      "Record T fs vs a node"
      [desc]
      "(Record T fs)"
      [hand (node record [ident "User", plain (List [ident "f"])])]
      [("T", "User"), ("fs", "[f]")],
    failsWith
      tc
      "Record T fs vs another tag"
      [desc]
      "(Record T fs)"
      [hand (node (tagRef "Sum" "Desc") [ident "User", plain (List [])])],
    bindsWith
      tc
      "a node written Shapes.Record"
      [desc]
      "(Record T fs)"
      [hand (node qualified [ident "User", plain (List [])])]
      [("T", "User")],
    failsWith
      tc
      "Record T fs vs code"
      [desc]
      "(Record T fs)"
      [s tc (ex "Record User []")],
    bindsWith
      tc
      "x :@ Nest (Record T fs)"
      [expr]
      "(x :@ Nest (Record T fs))"
      [hand nested]
      [("T", "User"), ("fs", "[]")],
    bindsWith tc "T at Con binds a name" [conS] "T" [s tc (ex "User")] [("T", "User")]
  ]
  where
    qualified =
      TagRef
        { written = noLocA (mkRdrQual (mkModuleName "Shapes") (mkDataOcc "Record")),
          constructor = record.constructor,
          shape = record.shape
        }
    nested =
      Term
        { at = noSrcSpan,
          metadata =
            [ Piece
                { tag = tagRef "Nest" "Meta",
                  fields = [node record [ident "User", plain (List [])]]
                }
            ],
          node = Ident (identifier "v")
        }

metadataTests :: Toolchain -> [Test]
metadataTests tc =
  [ bindsWith
      tc
      "(x, y) vs (1, 2) :@ A"
      [expr]
      "(x, y)"
      [s tc (ex "(1, 2) :@ A")]
      [("x", "1"), ("y", "2")],
    bindsWith
      tc
      "(g : gs) vs [a, b] :@ A"
      [listOf expr]
      "(g : gs)"
      [s tc (ex "[a, b] :@ A")]
      [("g", "a"), ("gs", "[b]")],
    bindsWith
      tc
      "(x :@ A) keeps A :@ B"
      [expr]
      "(x :@ A)"
      [s tc (ex "v :@ A :@ B")]
      [("x", "v :@ A :@ B")],
    bindsWith
      tc
      "(x :@ B) vs v :@ A :@ B"
      [expr]
      "(x :@ B)"
      [s tc (ex "v :@ A :@ B")]
      [("x", "v :@ A :@ B")],
    failsWith tc "(x :@ A) vs v" [expr] "(x :@ A)" [s tc (ex "v")],
    failsWith tc "(x :@ A) vs v :@ B" [expr] "(x :@ A)" [s tc (ex "v :@ B")],
    bindsWith
      tc
      "x :@ Key k"
      [expr]
      "(x :@ Key k)"
      [s tc (ex "v :@ Key \"1\"")]
      [("k", "\"1\"")],
    bindsWith
      tc
      "two pieces take one"
      [expr]
      "(x :@ Key a :@ Key b)"
      [s tc (ex "v :@ Key \"1\"")]
      [("a", "\"1\""), ("b", "\"1\"")],
    failsWith
      tc
      "the first piece that fits, no retry"
      [expr, strS]
      "(x :@ Key k) k"
      [s tc (ex "v :@ Key \"1\" :@ Key \"2\""), s tc (ex "\"2\"")],
    bindsWith
      tc
      "the first piece whose fields fit"
      [expr]
      "(x :@ Key \"2\")"
      [s tc (ex "v :@ Key \"1\" :@ Key \"2\"")]
      [("x", "v :@ Key \"1\" :@ Key \"2\"")],
    bindsWith
      tc
      "x :@ Default d"
      [expr]
      "(x :@ Default d)"
      [s tc (ex "v :@ Default (-1)")]
      [("d", "-1")],
    bindsWith
      tc
      "(x :@ A :: t) vs (v :@ A :: T)"
      [expr]
      "(x :@ A :: t)"
      [s tc (ex "v :@ A :: T")]
      [("x", "v :@ A"), ("t", "T")],
    failsWith
      tc
      "(x :@ A :: t) vs (v :: T) :@ A"
      [expr]
      "(x :@ A :: t)"
      [s tc (ex "(v :: T) :@ A")]
  ]

repeatedTests :: Toolchain -> [Test]
repeatedTests tc =
  [ two "x x vs 1 1" "x x" "1" "1" True,
    two "x x vs 1 2" "x x" "1" "2" False,
    two "x x vs metadata on one" "x x" "v :@ A" "v" False,
    two "x x vs metadata in another order" "x x" "v :@ A :@ B" "v :@ B :@ A" False,
    two "x x vs Just and Data.Maybe.Just" "x x" "Just 1" "Data.Maybe.Just 1" False,
    bindsWith
      tc
      "x x vs the same code"
      [expr, expr]
      "x x"
      [s tc (ex "a + b"), s tc (ex "a + b")]
      [("x", "{e: a + b}")],
    bindsWith
      tc
      "x x vs f (x) and f x"
      [expr, expr]
      "x x"
      [s tc (ex "f (x)"), s tc (ex "f x")]
      [("x", "f x")],
    two "x@(a, b) x" "x@(a, b) x" "(1, 2)" "(1, 2)" True,
    two "x@_ x vs 1 2" "x@_ x" "1" "2" False,
    two "x@_ x vs 1 1" "x@_ x" "1" "1" True,
    two "x x@_ vs 1 2" "x x@_" "1" "2" False,
    two "x x@_ vs 1 1" "x x@_" "1" "1" True
  ]
  where
    two n text a b ok
      | ok = bindsWith tc n [expr, expr] text [s tc (ex a), s tc (ex b)] [("x", a)]
      | otherwise = failsWith tc n [expr, expr] text [s tc (ex a), s tc (ex b)]

headTests :: Toolchain -> [Test]
headTests tc =
  [ failsWith tc "too few terms" [expr, expr] "x y" [s tc (ex "1")],
    matchTest "_ binds nothing" $ do
      r <- matching tc [expr] "_" [s tc (ex "1")]
      pure $
        r >>= \m -> case m of
          Just b | Map.null b -> Right ()
          _ -> Left "bound something, or no match",
    bindsWith tc "x@_ binds x" [expr] "x@_" [s tc (ex "1")] [("x", "1")]
  ]
