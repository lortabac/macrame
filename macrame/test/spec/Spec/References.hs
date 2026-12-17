{-# LANGUAGE MonoLocalBinds #-}

-- | Unit tests of names resolved where they are written: which names
-- of a body are looked up, and what they become where they land.
module Spec.References
  ( -- * Tests
    referenceTests,
  )
where

import Data.Data (Data, cast, gmapT)
import Data.Foldable (toList)
import Data.List (intercalate, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import GHC.Data.FastString (LexicalFastString (..), fsLit, unpackFS)
import GHC.Parser.Annotation (noLocA)
import GHC.Types.Name.Occurrence (OccName, mkDataOcc, mkTcOcc, mkVarOcc, varName)
import GHC.Types.Name.Reader (RdrName (..), mkRdrQual, mkRdrUnqual)
import GHC.Types.SrcLoc (noSrcSpan, unLoc)
import GHC.Unit.Module (Module, mkModuleName, moduleName)
import GHC.Utils.Outputable (Outputable, defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Expand
  ( Clause (..),
    Clauses (..),
    ExpandEnv (..),
    Expanded (..),
    Outcome (..),
    Rewritten (..),
    expandModule,
    expandUse,
  )
import Macrame.Internal.Hygiene (TypeArguments (..), scopingOf)
import Macrame.Internal.References
  ( Candidate (..),
    Choice (..),
    DefinedName (..),
    Landed (..),
    LandedAs (..),
    NameClass (..),
    Resolving (..),
    candidates,
    exclusionsOf,
    landingChoice,
    marker,
    markerIndex,
    markersIn,
  )
import Macrame.Internal.Scope (Entity (..), Resolution (..))
import Macrame.Internal.Table (WrittenSpace (..), writtenName)
import Macrame.Internal.Term
  ( IdentSource (..),
    Identifier (..),
    Landing (..),
    Meaning (..),
    NameAnswers (..),
    Node (..),
    Piece (..),
    TagRef (..),
    Term (..),
    erase,
  )
import Macrame.Internal.Writer (writeDecls, writeExpr)
import Spec.Expand (Setup (..), oneMessage, setup)
import Spec.Session (Toolchain)
import Spec.Term (moduleNamed, testModule)
import Spec.Test (Test (..), Verdict (..))

-- | All the tests.
referenceTests :: Toolchain -> [Test]
referenceTests tc = candidateTests tc ++ landingTests ++ markerTests ++ expansionTests tc

-- * Candidates

candidateTests :: Toolchain -> [Test]
candidateTests tc =
  [ looks "an identifier" ["macro c = foo"] "c" [("foo", WrittenValue)],
    looks
      "an uppercase identifier, in both name spaces"
      ["macro c = Foo"]
      "c"
      [("Foo", WrittenConstructor), ("Foo", WrittenType)],
    looks
      "a macro name is not one"
      ["macro double x = x", "macro c = expand double 1"]
      "c"
      [],
    looks
      "free names of code, not local ones"
      ["macro double x = let y = x in y + negate z"]
      "double"
      [("+", WrittenValue), ("negate", WrittenValue), ("z", WrittenValue)],
    looks
      "binders, type variables and head variables are not"
      ["macro eqs n = [d| n :: a -> a; n v = id v |]"]
      "eqs"
      [("id", WrittenValue)],
    looks
      "a field label, with its constructor"
      ["macro double x = R {size = x}"]
      "double"
      [("R", WrittenConstructor), ("size", WrittenField (Just "R"))],
    looks
      "the variable of a pun in a construction"
      ["macro c = R {size}"]
      "c"
      [ ("R", WrittenConstructor),
        ("size", WrittenValue),
        ("size", WrittenField (Just "R"))
      ],
    looks
      "a pun to a local variable: its label only"
      ["macro double x = let size = x in R {size}"]
      "double"
      [("R", WrittenConstructor), ("size", WrittenField (Just "R"))],
    looks
      "a field of an update has no constructor"
      ["macro double x = x {size = 1}"]
      "double"
      [("size", WrittenField Nothing)],
    looks
      "a pun in a pattern binds"
      ["macro double x = case x of R {size} -> size"]
      "double"
      [("R", WrittenConstructor), ("size", WrittenField (Just "R"))],
    looks
      "the method binder and signature of an instance"
      [ "macro classN T = [d|",
        "    instance Show T where",
        "      show :: T -> String",
        "      show _ = \"\"",
        "  |]"
      ]
      "classN"
      [ ("Show", WrittenConstructor),
        ("Show", WrittenType),
        ("String", WrittenConstructor),
        ("String", WrittenType),
        ("show", WrittenMember (Just "Show")),
        ("show", WrittenMember (Just "Show"))
      ],
    looks "nothing inside a record wildcard" ["macro c = let size = 1 in R {..}"] "c" []
  ]
  where
    looks n ls m want = Test ("references: candidates: " ++ n) $ do
      r <- setup tc ls
      pure $ case r of
        Left e -> FailedWith e
        Right s -> case Map.lookup (Entity testModule (mkVarOcc m)) s.env.table of
          Nothing -> FailedWith ("no macro " ++ m)
          Just cs ->
            let got =
                  sort
                    [ (writtenName (unLoc c.written), c.writtenSpace)
                    | cl <- toList cs.clauses,
                      let sc = scopingOf NoRequiredTypeArguments cl.body
                          ex = exclusionsOf sc s.env.binders,
                      c <- candidates ex cl.body
                    ]
             in if got == sort want then Passed else FailedWith ("got " ++ show got)

-- * Landing

landingTests :: [Test]
landingTests =
  [ lands "a value" ValueLanding none (value "x") (Just "Lib.x"),
    lands "not found: as written" ValueLanding none (con NotInScope NotInScope) Nothing,
    lands "a type" TypeLanding none (con mkT tyT) (Just "Lib.T"),
    lands "a constructor" ValueLanding none (con mkT tyT) (Just "Lib.MkT"),
    lands
      "a promoted constructor, when no type"
      TypeLanding
      none
      (con mkT NotInScope)
      (Just "Lib.MkT"),
    lands "a lowercase name in a type stays" TypeLanding none (value "x") Nothing,
    lands "a binder stays" BinderLanding none (value "x") Nothing,
    lands
      "a name the use defines stays"
      ValueLanding
      (defines ValueOrField)
      (value "x")
      Nothing,
    lands
      "a name the use defines in another name space is resolved"
      ValueLanding
      (defines Type)
      (value "x")
      (Just "Lib.x"),
    lands
      "a qualified name is never excepted"
      ValueLanding
      (defines ValueOrField)
      (ident (mkRdrQual (mkModuleName "L") (mkVarOcc "x")) (answers (var "x") NotInScope))
      (Just "Lib.x"),
    lands "no answers: as written" ValueLanding none (ident x NotLookedUp) Nothing,
    lands
      "a decided name stays"
      ValueLanding
      none
      (ident x (Decided (Orig lib (mkVarOcc "y"))))
      (Just "Lib.y"),
    Test "references: landing: an ambiguous name is marked" . pure $
      case landingChoice none ValueLanding (ident x (answers twoXs NotInScope)) of
        Mark _ -> Passed
        _ -> FailedWith "not marked"
  ]
  where
    none = Resolving Set.empty
    defines c = Resolving (Set.singleton (DefinedName (LexicalFastString (fsLit "x")) c))
    x = mkRdrUnqual (mkVarOcc "x")
    value s = ident (mkRdrUnqual (mkVarOcc s)) (answers (var s) NotInScope)
    con v t = ident (mkRdrUnqual (mkDataOcc "T")) (answers v t)
    var s = Found (Entity lib (mkVarOcc s))
    mkT = Found (Entity lib (mkDataOcc "MkT"))
    tyT = Found (Entity lib (mkTcOcc "T"))
    twoXs = Ambiguous (Entity lib (mkVarOcc "x")) (Entity other (mkVarOcc "x") :| [])
    lands n l r i want = Test ("references: landing: " ++ n) . pure $
      case landingChoice r l i of
        Emit name _
          | Just w <- want, shownName name == w -> Passed
          | Nothing <- want, name == i.name -> Passed
          | otherwise -> FailedWith ("emits " ++ shownName name)
        Mark _ -> FailedWith "marked"

-- | Answers of a name: as a value, as a type.
answers :: Resolution -> Resolution -> Meaning
answers v t =
  LookedUp
    NameAnswers {asValue = v, asType = t, writtenAt = noSrcSpan, clauseText = Nothing}

ident :: RdrName -> Meaning -> Identifier
ident r m =
  Identifier
    { name = r,
      at = noSrcSpan,
      writtenIn = moduleNamed "Lib",
      referent = Nothing,
      from = FromClause,
      meaning = m
    }

-- * Markers

markerTests :: [Test]
markerTests =
  [ Test "references: markers: numbered and read back" . pure $
      if markerIndex (marker 3 varName) == Just 3 && markerIndex x == Nothing
        then Passed
        else FailedWith "not read back",
    found "in a decided identifier" (Decided (marker 2 varName)) [2],
    found "none in a name as written" NotLookedUp [],
    -- Metadata is never written: a marker there is never reported.
    Test "references: markers: none in metadata" . pure $
      let marked = plain (Ident (ident x (Decided (marker 1 varName))))
          tag =
            TagRef
              { written = noLocA (mkRdrUnqual (mkDataOcc "T")),
                constructor = tEntity,
                shape = tEntity
              }
          tEntity = Entity lib (mkDataOcc "T")
          t = (plain Unit) {metadata = [Piece tag [marked]]}
       in if null (markersIn t) then Passed else FailedWith (show (markersIn t))
  ]
  where
    x = mkRdrUnqual (mkVarOcc "x")
    plain n = Term {at = noSrcSpan, metadata = [], node = n}
    found n m want =
      Test ("references: markers: " ++ n) . pure $
        let t = Term {at = noSrcSpan, metadata = [], node = Ident (ident x m)}
         in if markersIn t == want then Passed else FailedWith (show (markersIn t))

-- * Expansion

expansionTests :: Toolchain -> [Test]
expansionTests tc =
  [ expands
      "a found name becomes an original name"
      ["macro double x = negate x", "y = expand double 1"]
      [("negate", WrittenValue, global mkVarOcc "negate")]
      "Lib.negate 1",
    expands
      "an identifier lands as a constructor"
      ["macro c = Foo", "y = expand c"]
      [ ("Foo", WrittenConstructor, Found (Entity lib (mkDataOcc "MkFoo"))),
        ("Foo", WrittenType, Found (Entity lib (mkTcOcc "Foo")))
      ]
      "Lib.MkFoo",
    expands
      "a name not stored stays as written"
      ["macro double x = negate x", "y = expand double 1"]
      []
      "negate 1",
    expands
      "a name dropped on the way is never reported"
      [ "macro drop1 _ = 1",
        "macro double x = expand drop1 (negate x)",
        "y = expand double 1"
      ]
      [("negate", WrittenValue, ambiguous "negate")]
      "1",
    expands
      "an ambiguous name that lands is reported"
      ["macro double x = negate x", "y = expand double 1"]
      [("negate", WrittenValue, ambiguous "negate")]
      (ambiguousAt "2:18"),
    expands
      "in code, an ambiguous name that lands is reported"
      ["macro double x = x + negate x", "y = expand double 1"]
      [("negate", WrittenValue, ambiguous "negate")]
      (ambiguousAt "2:22"),
    declares
      "names the use defines stay as written"
      [ "macro nothingD = [d| helper :: Int; helper = 1; n :: Int; n = helper |]",
        "expand nothingD"
      ]
      -- Int is not defined by the use: it is resolved.
      [ ("helper", WrittenValue, global mkVarOcc "helper"),
        ("Int", WrittenType, global mkTcOcc "Int")
      ]
      "helper :: Lib.Int; helper = 1; n :: Lib.Int; n = helper",
    declares
      "a qualified name is never excepted"
      [ "macro nothingD = [d| helper :: Int; helper = 1; n = L.helper |]",
        "expand nothingD"
      ]
      [("L.helper", WrittenValue, global mkVarOcc "helper")]
      "helper :: Int; helper = 1; n = Lib.helper",
    Test "references: expansion: both runs define the same names" $ do
      r <-
        setup
          tc
          [ "macro nothingD = [d| helper :: Int; helper = 1; data T = T |]",
            "expand nothingD"
          ]
      pure $ case r of
        Left e -> FailedWith e
        Right s -> case s.uses of
          [u] ->
            let x = expandUse (withRefs [] s).env Set.empty u
                names = sort [spelled d.spelling | d <- Set.toList x.defined]
             in -- T twice: the type and its constructor.
                if names == ["T", "T", "helper"] then Passed else FailedWith (show names)
          _ -> FailedWith "no use",
    Test "references: expansion: a failing declaration use reports once" $ do
      r <-
        setup
          tc
          [ "macro loop x = expand loop x",
            "macro nothingD = [d| z = expand loop 1 |]",
            "expand nothingD"
          ]
      pure $ case r of
        Left e -> FailedWith e
        Right s ->
          let ds = (expandModule s.env s.uses s.decls).diagnostics
           in if length ds == 1 then Passed else FailedWith (show (map oneMessage ds)),
    Test "references: expansion: each identifier that lands is recorded once" $ do
      r <- setup tc ["macro double x = x", "macro c = expand double foo", "y = expand c"]
      pure $ case r of
        Left e -> FailedWith e
        Right s -> case reverse s.uses of
          u : _ ->
            let refs = [("foo", WrittenValue, global mkVarOcc "foo")]
                x = expandUse (withRefs refs s).env Set.empty u
             in case x.landed of
                  [l]
                    | FromClause <- l.from,
                      ValueLanding <- l.landing,
                      ResolvedTo _ <- l.outcome ->
                        Passed
                  ls -> FailedWith (show (length ls) ++ " landed")
          [] -> FailedWith "no use"
  ]
  where
    spelled (LexicalFastString f) = unpackFS f
    ambiguousAt pos =
      unwords
        [ "failed: [Macrame] 'negate', written in a body in module 'Test', is",
          "ambiguous there: it could be Lib.negate or Other.negate negate",
          "(Test.hs:" ++ pos ++ ") in the expansion of Test.double, used at Test.hs:3:5"
        ]
    expands = lastUseGives (\t -> shown . qualified <$> writeExpr t)
    declares =
      lastUseGives (\t -> unwords . words . shownDecls . map qualified <$> writeDecls t)
    shownDecls ds = intercalate "; " (map shown ds)
    -- The last use of a module, expanded with the references given, and
    -- written by the function given.
    lastUseGives written n ls refs want = Test ("references: expansion: " ++ n) $ do
      r <- setup tc ls
      pure $ case r of
        Left e -> FailedWith e
        Right s -> case reverse s.uses of
          u : _ ->
            let got = case (expandUse (withRefs refs s).env Set.empty u).outcome of
                  Done t -> fromMaybe "not written" (written (erase t))
                  Failed d -> "failed: " ++ oneMessage d
                  _ -> "abandoned"
             in if got == want then Passed else FailedWith ("got " ++ got)
          [] -> FailedWith "no use"

-- | Every clause of the table with the references given.
withRefs :: [(String, WrittenSpace, Resolution)] -> Setup -> Setup
withRefs refs s = s {env = env'}
  where
    m = Map.fromList [((w, sp), r) | (w, sp, r) <- refs]
    env' = s.env {table = Map.map withClauses s.env.table}
    withClauses cs = cs {clauses = fmap (\c -> c {references = m}) cs.clauses}

-- | Found in Lib, with the name space given.
global :: (String -> OccName) -> String -> Resolution
global space s = Found (Entity lib (space s))

ambiguous :: String -> Resolution
ambiguous s = Ambiguous (Entity lib (mkVarOcc s)) (Entity other (mkVarOcc s) :| [])

lib, other :: Module
lib = moduleNamed "Lib"
other = moduleNamed "Other"

-- | Original names as qualified ones, so they show.
qualified :: (Data a) => a -> a
qualified x = case cast x of
  Just (Orig m o) -> fromMaybe x (cast (Qual (moduleName m) o))
  _ -> gmapT qualified x

shown :: (Outputable a) => a -> String
shown = showSDocOneLine defaultSDocContext . ppr

shownName :: RdrName -> String
shownName = shown . qualified
