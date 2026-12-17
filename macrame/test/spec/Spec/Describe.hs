-- | Unit tests of reading declarations for descOf: which ones it
-- accepts, and the terms it reads from them.
module Spec.Describe
  ( -- * Tests
    describeTests,
  )
where

import Data.Foldable (toList)
import Data.Functor.Identity (Identity (..))
import Data.List (intercalate)
import Data.Map.Strict qualified as Map
import GHC.Hs (GhcPs, HsDecl (..), HsModule (..), TyClDecl, tyClDeclLName)
import GHC.Types.Name.Occurrence (mkDataOcc, occNameString)
import GHC.Types.Name.Reader (mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), noSrcSpan, unLoc)
import GHC.Utils.Outputable (Outputable, SDoc, defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Describe (accepted, fieldUseSpans, readDeclaration)
import Macrame.Internal.Description (Constructors (..))
import Macrame.Internal.Diagnostic (DeclarationKind (..), UnsupportedFeature (..))
import Macrame.Internal.Pattern (Lookups (..))
import Macrame.Internal.Reader (Got (..))
import Macrame.Internal.Report (message)
import Macrame.Internal.Term
  ( IdentSource (..),
    Identifier (..),
    Meaning (..),
    Node (..),
    Term (..),
    pprTerm,
  )
import Spec.Parse (parseModuleFlags)
import Spec.Pattern (lookups)
import Spec.Session (Toolchain)
import Spec.Term (testModule)
import Spec.Test (Test (..), Verdict (..))

-- | All descOf reading tests.
describeTests :: Toolchain -> [Test]
describeTests tc =
  [ reads'
      "a sum"
      ["data T = Red | Green | Blue"]
      "[PosCon Red [], PosCon Green [], PosCon Blue []]",
    reads'
      "records, fields declared together"
      ["data T = Circle Double | Rect { width, height :: Double }"]
      "[PosCon Circle [Double], RecCon Rect [(width :: Double), (height :: Double)]]",
    reads' "a newtype" ["newtype T = Age Int"] "[PosCon Age [Int]]",
    reads' "no constructors" ["data T"] "[]",
    reads'
      "a backtick constructor"
      ["data T = Int `Pair` Int"]
      "[PosCon Pair [Int, Int]]",
    reads'
      "marks and UNPACK"
      ["data T = S !Int {-# UNPACK #-} !Int ~Int"]
      "[PosCon S [Int, Int, Int]]",
    reads'
      "record marks, UNPACK and docs"
      [ "data T = R",
        "  { a :: !Int,",
        "    b, c :: {-# UNPACK #-} !Int -- ^ doc",
        "  }"
      ]
      "[RecCon R [(a :: Int), (b :: Int), (c :: Int)]]",
    reads'
      "docs and deriving"
      [ "-- | A type.",
        "data T",
        "  = -- | A constructor.",
        "    D Int",
        "  deriving (Show)"
      ]
      "[PosCon D [Int]]",
    reads' "empty braces" ["data T = E {}"] "[PosCon E []]",
    reads' "an inline kind signature" ["data T :: Type -> Type"] "[]",
    reads' "a standalone kind signature" ["type T :: Type", "data T = T"] "[PosCon T []]",
    reads'
      "types as terms"
      ["data T = T (Maybe Int) [Int] (Int -> Bool)"]
      "[PosCon T [Maybe Int, [Int], {t: Int -> Bool}]]",
    reads'
      "a field use, checked"
      ["data T = T (expand pair Int)"]
      "[PosCon T [Checked]] uses 1",
    readsWithout
      "a field use, not checked: no arguments, nothing inside read"
      ["data T = T (expand pair (Int :@ Nope))"]
      "[PosCon T [expand pair]] uses 1",
    reads'
      "uses in an application, a list, a tuple and code"
      [ "data T = T",
        "  (Maybe (expand pair Int))",
        "  [expand pair Int]",
        "  (expand pair Int, Int)",
        "  (Int -> expand pair Int)"
      ]
      ( "[PosCon T [Maybe Checked, [Checked], (Checked, Int),"
          ++ " {t: Int -> Hole%0 | Hole%0 = Checked}]] uses 4"
      ),
    rejects
      "a bad metadata chain"
      ["data T = T (Int :@ Nope)"]
      "The tag 'Nope' is not a data constructor in scope",
    refuses "parameters" ["data T a = T a"] "HasTypeParameters",
    refuses "a datatype context" ["data Show Int => T = T Int"] "DatatypeContext",
    refuses "GADT syntax" ["data T where", "  T :: Int -> T"] "GadtSyntax",
    refuses
      "existential variables"
      ["data T = A | forall a. Ex a"]
      "ExistentialVariables Ex",
    refuses
      "a constructor context"
      ["data T = Show Int => Cx Int"]
      "ConstructorContext Cx",
    refuses "an operator constructor" ["data T = Int :+ Int"] "ConstructorIsOperator :+",
    refuses "a synonym" ["type T = Int"] "TypeSynonym",
    refuses "a class" ["class T a"] "ClassDeclaration",
    refuses "a type family" ["type family T a"] "TypeFamily",
    refuses "a data family" ["data family T a"] "DataFamily",
    refuses "type data" ["type data T = A"] "TypeDataDeclaration"
  ]
  where
    reads' n ls want = readTest tc n ls True want
    readsWithout n ls want = readTest tc n ls False want
    rejects n ls want = readTest tc n ls True want
    refuses n ls want = Test ("describe: refuses " ++ n) $ do
      found <- declarationT tc ls
      pure $ case found of
        Left e -> FailedWith e
        Right d -> case accepted d of
          Left f | featureText f == want -> Passed
          Left f -> FailedWith ("got " ++ featureText f)
          Right _ -> FailedWith "accepted"

-- | Read the declaration of T. With the flag, each use in a field type
-- has a checked term in the map: an identifier @Checked@.
readTest :: Toolchain -> String -> [String] -> Bool -> String -> Test
readTest tc n ls withMap want = Test ("describe: " ++ n) $ do
  found <- declarationT tc ls
  pure $ case found of
    Left e -> FailedWith e
    Right d -> case accepted d of
      Left f -> FailedWith ("refused: " ++ featureText f)
      Right a ->
        let checked
              | withMap = Map.fromList [(r, checkedTerm) | r <- fieldUseSpans d]
              | otherwise = Map.empty
            got = case runIdentity (readDeclaration lookups.tag testModule checked a) of
              Got cs ->
                oneLine (pprTerm cs.term)
                  ++ uses (length cs.fieldUses)
              Rejected ds -> intercalate " | " (map render (toList ds))
         in if got == want then Passed else FailedWith ("got " ++ show got)
  where
    checkedTerm =
      Term
        { at = noSrcSpan,
          metadata = [],
          node =
            Ident
              Identifier
                { name = checkedName,
                  at = noSrcSpan,
                  writtenIn = testModule,
                  referent = Nothing,
                  from = FromClause,
                  meaning = NotLookedUp
                }
        }
    checkedName = mkRdrUnqual (mkDataOcc "Checked")
    uses k = if k == 0 then "" else " uses " ++ show k
    render = drop (length "[Macrame] ") . unwords . words . oneLineDoc . message

-- | Parse a module with these lines and find the declaration of T.
declarationT :: Toolchain -> [String] -> IO (Either String (TyClDecl GhcPs))
declarationT tc ls = do
  let flags =
        ["-haddock"]
          ++ map
            ("-X" ++)
            [ "GADTs",
              "TypeFamilies",
              "TypeData",
              "DatatypeContexts",
              "StrictData",
              "StandaloneKindSignatures",
              "TypeOperators",
              "DataKinds",
              "TemplateHaskell"
            ]
      text = unlines ("module Test where" : ls)
  parsed <- parseModuleFlags tc flags text
  pure $ case parsed of
    Nothing -> Left "does not parse"
    Just m -> case [d | L _ (TyClD _ d) <- m.hsmodDecls, isT d] of
      d : _ -> Right d
      [] -> Left "no declaration of T"
  where
    isT d = occNameString (rdrNameOcc (unLoc (tyClDeclLName d))) == "T"

featureText :: UnsupportedFeature -> String
featureText f = case f of
  HasTypeParameters -> "HasTypeParameters"
  DatatypeContext -> "DatatypeContext"
  GadtSyntax -> "GadtSyntax"
  ExistentialVariables c -> "ExistentialVariables " ++ oneLine c
  ConstructorContext c -> "ConstructorContext " ++ oneLine c
  ConstructorIsOperator c -> "ConstructorIsOperator " ++ oneLine c
  NotDataDeclaration k -> case k of
    TypeSynonym -> "TypeSynonym"
    ClassDeclaration -> "ClassDeclaration"
    TypeFamily -> "TypeFamily"
    DataFamily -> "DataFamily"
    TypeDataDeclaration -> "TypeDataDeclaration"
    OtherDeclaration -> "OtherDeclaration"

oneLine :: (Outputable a) => a -> String
oneLine = oneLineDoc . ppr

oneLineDoc :: SDoc -> String
oneLineDoc = showSDocOneLine defaultSDocContext
