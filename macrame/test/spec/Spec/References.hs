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
import Data.List (intercalate, nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import GHC.Data.FastString (LexicalFastString (..), fsLit, unpackFS)
import GHC.Data.Strict qualified as Strict
import GHC.Parser.Annotation (noLocA)
import GHC.Types.Name.Occurrence
  ( OccName,
    mkDataOcc,
    mkRecFieldOccFS,
    mkTcOcc,
    mkVarOcc,
    occNameString,
    varName,
  )
import GHC.Types.Name.Reader (RdrName (..), mkRdrQual, mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc
  ( RealSrcSpan,
    SrcSpan (..),
    mkRealSrcLoc,
    mkRealSrcSpan,
    mkSrcLoc,
    mkSrcSpan,
    noSrcSpan,
    srcSpanStartCol,
    srcSpanStartLine,
    unLoc,
  )
import GHC.Unit.Module (Module, mkModuleName, moduleName)
import GHC.Utils.Outputable (Outputable, defaultSDocContext, ppr, showSDocOneLine)
import Macrame.Internal.Capture (Recorded (..))
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    Frame (..),
    GeneratedNameMismatch (..),
    Global (..),
  )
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
  ( BodyNames (..),
    Candidate (..),
    Choice (..),
    DefinedName (..),
    Landed (..),
    LandedAs (..),
    NameClass (..),
    OwnLanding (..),
    ReferenceKind (..),
    ResolveEnv (..),
    ResolvedBody (..),
    ResolvedName (..),
    Resolving (..),
    candidates,
    capturable,
    exclusionsOf,
    landingChoice,
    marker,
    markerIndex,
    markersIn,
    referenceOf,
    resolveBody,
    resolvedIn,
  )
import Macrame.Internal.Scope (Entity (..), Resolution (..))
import Macrame.Internal.Table (WrittenSpace (..), writtenName)
import Macrame.Internal.Term
  ( ClauseRef (..),
    IdentSource (..),
    Identifier (..),
    Landing (..),
    Meaning (..),
    NameAnswers (..),
    Node (..),
    Piece (..),
    Sorted (..),
    TagRef (..),
    Term (..),
    Use (..),
    Written (..),
    erase,
  )
import Macrame.Internal.Writer (writeDecls, writeExpr)
import Spec.Expand (Setup (..), oneMessage, setup)
import Spec.Session (Toolchain)
import Spec.Term (moduleNamed, testModule)
import Spec.Test (Test (..), Verdict (..))

-- | All the tests.
referenceTests :: Toolchain -> [Test]
referenceTests tc =
  candidateTests tc
    ++ landingTests
    ++ markerTests
    ++ expansionTests tc
    ++ ownClauseTests tc
    ++ lookedUpTests tc
    ++ captureRuleTests
    ++ referenceOfTests
    ++ resolvedInTests tc
    ++ ownExpansionTests tc
    ++ resolvedNameTests tc
    ++ mismatchTests tc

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
    looks "nothing inside a record wildcard" ["macro c = let size = 1 in R {..}"] "c" [],
    looks
      "no variable of a pattern synonym, but the same name out of its scope"
      [ "macro double x = x",
        "macro classN P = [d|",
        "    pattern P a <- (f a -> (a, g a -> b)) where",
        "      P c = (\\d -> d) (expand double c) d",
        "        where e = a e",
        "  |]"
      ]
      "classN"
      [ ("a", WrittenValue),
        ("a", WrittenValue),
        ("d", WrittenValue),
        ("f", WrittenValue),
        ("g", WrittenValue)
      ],
    looks
      "nothing a wildcard in a pattern synonym may bind"
      [ "macro classN P = [d|",
        "    pattern P a <- a where",
        "      P R {..} = f",
        "      P b = g b",
        "  |]"
      ]
      "classN"
      [("g", WrittenValue)]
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
ident = identAt noSrcSpan

identAt :: SrcSpan -> RdrName -> Meaning -> Identifier
identAt at r m =
  Identifier
    { name = r,
      at,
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
          let ds = (expandModule s.env s.uses mempty s.decls).diagnostics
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
    withClauses cs = cs {clauses = fmap (\c -> c {references = LookedUpIn m}) cs.clauses}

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

-- * Own clauses

-- | Where the tests put the code of a body: line 9 of Test.hs.
landsHere :: SrcSpan
landsHere = RealSrcSpan landsHereReal Strict.Nothing

landsHereReal :: RealSrcSpan
landsHereReal = mkRealSrcSpan (at 1) (at 20)
  where
    at = mkRealSrcLoc (fsLit "Test.hs") 9

-- | A name the outermost use defines, as a value.
definesValue :: String -> Resolving
definesValue n =
  Resolving (Set.singleton (DefinedName (LexicalFastString (fsLit n)) ValueOrField))

-- | The first clause of a macro, resolved with the names given, as if
-- its code went to 'landsHere'. Nothing for the names: those of the
-- table, this module's own.
resolvedFirst ::
  Toolchain ->
  [String] ->
  String ->
  Maybe BodyNames ->
  Resolving ->
  IO (Either String ResolvedBody)
resolvedFirst tc ls m names resolving = do
  r <- setup tc ls
  pure $ do
    s <- r
    let missing = Left ("no macro " ++ m)
    cs <- maybe missing Right (Map.lookup (Entity testModule (mkVarOcc m)) s.env.table)
    let cl :| _ = cs.clauses
        scoping = scopingOf NoRequiredTypeArguments cl.body
        env =
          ResolveEnv
            { exclusions = exclusionsOf scoping s.env.binders,
              names = fromMaybe cl.references names,
              resolving,
              clauseText = cl.source,
              writtenIn = lib,
              landsAt = landsHere
            }
    Right (resolveBody env 0 cl.body)

-- | Resolving the body of a clause of this module.
ownClauseTests :: Toolchain -> [Test]
ownClauseTests tc =
  [ ownNames
      "values in code, each place written"
      [ "macro double x = let y = x in",
        "  y + negate z + size (R {size = q}) + L.q + T.f"
      ]
      "double"
      none
      ["+", "+", "+", "+", "negate", "q", "size", "z"],
    ownNames
      "not a name the use defines"
      ["macro double x = let y = x in negate z"]
      "double"
      (definesValue "z")
      ["negate"],
    ownNames "the variable of a pun" ["macro c = R {size}"] "c" none ["size"],
    ownNames
      "not binders, members or types"
      [ "macro classN T = [d|",
        "    instance Show T where",
        "      show :: T -> String",
        "      show v = id v",
        "  |]"
      ]
      "classN"
      none
      ["id"],
    ownNames "not a name alone" ["macro c = foo"] "c" none [],
    Test "references: own clause: a name alone keeps where it was written" $ do
      r <- resolvedFirst tc ["macro c = foo"] "c" Nothing none
      pure $ case r of
        Left e -> FailedWith e
        Right b -> case b.term.node of
          Ident i
            | WrittenHere w <- i.meaning,
              w.clause == ClauseRef "c" 0,
              w.at == i.at,
              w.clauseText /= Nothing ->
                Passed
          _ -> FailedWith "no WrittenHere",
    Test "references: own clause: a constructor alone is marked too" $ do
      r <- resolvedFirst tc ["macro c = Foo"] "c" Nothing none
      pure $ case r of
        Left e -> FailedWith e
        Right b -> case b.term.node of
          Ident i | WrittenHere _ <- i.meaning -> Passed
          _ -> FailedWith "no WrittenHere"
  ]
  where
    none = Resolving Set.empty
    ownNames n ls m resolving want = Test ("references: own clause: " ++ n) $ do
      r <- resolvedFirst tc ls m Nothing resolving
      pure $ case r of
        Left e -> FailedWith e
        Right b ->
          let got = sort [shown o.name | o <- b.ownLandings]
              at = nub [o.landedIn | o <- b.ownLandings]
           in if got == want && all (== landsHereReal) at && null b.resolvedNames
                then Passed
                else FailedWith ("got " ++ show got)

-- | The references found in the code of another module's clause.
lookedUpTests :: Toolchain -> [Test]
lookedUpTests tc =
  [ found
      "names in code, with where they were written"
      ["macro double x = let y = x in negate y + L.negate y"]
      "double"
      [("negate", WrittenValue, global mkVarOcc "negate")]
      [("negate", ValueOrField, "name")],
    found
      "not instance members"
      [ "macro classN T = [d|",
        "    instance Show T where",
        "      show _ = \"\"",
        "  |]"
      ]
      "classN"
      [("show", WrittenMember (Just "Show"), global mkVarOcc "show")]
      [],
    found
      "not a label of a construction"
      ["macro c = R {size = 1}"]
      "c"
      [("size", WrittenField (Just "R"), Found (Entity lib sizeField))]
      [],
    found
      "a label of an update, judged among fields"
      ["macro double x = x {size = 1}"]
      "double"
      [("size", WrittenField Nothing, Found (Entity lib sizeField))]
      [("size", ValueOrField, "update label")],
    found
      "a constructor and a type"
      ["macro c = let v = Just 1 :: Maybe Int in v"]
      "c"
      [ ("Just", WrittenConstructor, global mkDataOcc "Just"),
        ("Maybe", WrittenType, global mkTcOcc "Maybe")
      ]
      [("Just", Constructor, "name"), ("Maybe", Type, "name")]
  ]
  where
    kindOf x = case x.kind of
      NameReference -> "name"
      UpdateLabel -> "update label"
    sizeField = mkRecFieldOccFS (fsLit "R") (fsLit "size")
    found n ls m refs want = Test ("references: looked up: " ++ n) $ do
      let names = LookedUpIn (Map.fromList [((w, sp), x) | (w, sp, x) <- refs])
      r <- resolvedFirst tc ls m (Just names) (Resolving Set.empty)
      pure $ case r of
        Left e -> FailedWith e
        Right b ->
          let described x = (shown x.name, x.nameClass, kindOf x)
              got = sort (nub (map described b.resolvedNames))
              inLib = all (\x -> x.writtenIn == lib) b.resolvedNames
           in if got == sort want && inLib && null b.ownLandings
                then Passed
                else FailedWith ("got " ++ show got)

-- | Which names alone are kept to check for capture.
captureRuleTests :: [Test]
captureRuleTests =
  [ rule "a value of an own clause" (writtenHere x) ValueLanding FromClause none True,
    rule "not in a type" (writtenHere x) TypeLanding FromClause none False,
    rule "not at a binder" (writtenHere x) BinderLanding FromClause none False,
    rule "not a method binder" (writtenHere x) MemberLanding FromClause none False,
    rule "not a built name" (writtenHere x) ValueLanding FromBuilt none False,
    rule "not from a description" (writtenHere x) ValueLanding FromDescription none False,
    rule "not qualified" (writtenHere qualX) ValueLanding FromClause none False,
    rule "not a constructor" (writtenHere conX) ValueLanding FromClause none False,
    rule "not one the use defines" (writtenHere x) ValueLanding FromClause definesX False,
    rule "not a name looked up" lookedUp ValueLanding FromClause none False,
    rule "not an unknown place written" unknownPlace ValueLanding FromClause none False,
    Test "references: capture: lands at the location given" . pure $
      case capturable none ValueLanding landsHere (writtenHere x) of
        Just o | o.landedIn == landsHereReal -> Passed
        _ -> FailedWith "wrong landing",
    Test "references: capture: not at an unknown landing" . pure $
      case capturable none ValueLanding noSrcSpan (writtenHere x) of
        Nothing -> Passed
        Just _ -> FailedWith "kept"
  ]
  where
    none = Resolving Set.empty
    definesX = definesValue "x"
    x = mkRdrUnqual (mkVarOcc "x")
    qualX = mkRdrQual (mkModuleName "L") (mkVarOcc "x")
    conX = mkRdrUnqual (mkDataOcc "X")
    here = mkSrcSpan (mkSrcLoc (fsLit "Test.hs") 2 11) (mkSrcLoc (fsLit "Test.hs") 2 12)
    written at = Written {clause = ClauseRef "c" 0, at, clauseText = Nothing}
    writtenHere r = identAt here r (WrittenHere (written here))
    lookedUp = identAt here x (answers NotInScope NotInScope)
    unknownPlace = ident x (WrittenHere (written noSrcSpan))
    withSource src i =
      Identifier
        { name = i.name,
          at = i.at,
          writtenIn = i.writtenIn,
          referent = i.referent,
          from = src,
          meaning = i.meaning
        }
    rule n i l src r want = Test ("references: capture: " ++ n) . pure $
      case capturable r l landsHere (withSource src i) of
        Just _ | want -> Passed
        Nothing | not want -> Passed
        _ -> FailedWith (if want then "not kept" else "kept")

-- | The reference a landed name makes.
referenceOfTests :: [Test]
referenceOfTests =
  [ ref "a value" (landed ValueLanding (ResolvedTo xValue)) (Just ValueOrField),
    ref "a constructor" (landed ValueLanding (ResolvedTo xCon)) (Just Constructor),
    ref "a type" (landed TypeLanding (ResolvedTo (Entity lib (mkTcOcc "X")))) (Just Type),
    ref "a field is a value" (landed ValueLanding (ResolvedTo field)) (Just ValueOrField),
    ref "not a binder" (landed BinderLanding (ResolvedTo xValue)) Nothing,
    ref "not a method binder" (landed MemberLanding (ResolvedTo xValue)) Nothing,
    ref "not left as written" (landed ValueLanding LeftAsWritten) Nothing,
    ref "not a marker" (landed ValueLanding Marked) Nothing,
    ref "not qualified" (landedAs qualX ValueLanding (ResolvedTo xValue)) Nothing
  ]
  where
    xValue = Entity lib (mkVarOcc "x")
    xCon = Entity lib (mkDataOcc "X")
    field = Entity lib (mkRecFieldOccFS (fsLit "R") (fsLit "x"))
    qualX = mkRdrQual (mkModuleName "L") (mkVarOcc "x")
    landed = landedAs (mkRdrUnqual (mkVarOcc "x"))
    landedAs name l o =
      Landed
        { from = FromClause,
          writtenIn = other,
          name,
          landing = l,
          landedAt = noSrcSpan,
          outcome = o
        }
    ref n l want = Test ("references: reference of: " ++ n) . pure $
      case (referenceOf l, want) of
        (Just r, Just c) | r.nameClass == c, r.writtenIn == other -> Passed
        (Nothing, Nothing) -> Passed
        _ -> FailedWith "wrong reference"

-- | The entities a term names.
resolvedInTests :: Toolchain -> [Test]
resolvedInTests tc =
  [ Test "references: resolved in: a decided identifier, not metadata" . pure $
      let e = Entity lib (mkVarOcc "y")
          decided = plain (Ident (ident x (Decided (Orig lib (mkVarOcc "y")))))
          tag =
            TagRef
              { written = noLocA (mkRdrUnqual (mkDataOcc "T")),
                constructor = Entity lib (mkDataOcc "T"),
                shape = Entity lib (mkDataOcc "T")
              }
          inMeta = (plain Unit) {metadata = [Piece tag [decided]]}
       in if resolvedIn decided == Set.singleton e && Set.null (resolvedIn inMeta)
            then Passed
            else FailedWith "wrong entities",
    Test "references: resolved in: names in code" $ do
      r <- setup tc ["macro double x = let y = x in negate y", "y = expand double 1"]
      pure $ case r of
        Left e -> FailedWith e
        Right s -> case reverse s.uses of
          u : _ ->
            let refs = [("negate", WrittenValue, global mkVarOcc "negate")]
                negate' = Entity lib (mkVarOcc "negate")
             in case (expandUse (withRefs refs s).env Set.empty u).outcome of
                  Done t | Set.member negate' (resolvedIn (erase t)) -> Passed
                  _ -> FailedWith "not found"
          [] -> FailedWith "no use"
  ]
  where
    x = mkRdrUnqual (mkVarOcc "x")
    plain n = Term {at = noSrcSpan, metadata = [], node = n}

-- * Expansion of own clauses

-- | What expansion records of this module's clauses.
ownExpansionTests :: Toolchain -> [Test]
ownExpansionTests tc =
  [ recorded
      "a use in an argument: its names carry its location"
      ["macro double x = sum x", "macro c = [a, b]", "y = expand double (expand c)"]
      $ \u rs ->
        let byName n = [r | r <- rs, shown r.landing.name == n]
            inner = case u.term.node of
              Use v | [arg] <- v.arguments -> arg.at
              _ -> noSrcSpan
            at r = Just r.landing.landedIn
            realOf sp = case sp of
              RealSrcSpan x _ -> Just x
              UnhelpfulSpan _ -> Nothing
            -- The names of c land in double's body: its frame.
            frames r = [(shown f.macro.name, f.at) | f <- r.chain]
         in case (byName "sum", byName "a", byName "b") of
              ([s], [a], [b])
                | at s == realOf u.term.at,
                  at a == realOf inner,
                  at b == realOf inner,
                  frames a == [("double", u.term.at)] ->
                    Nothing
              _ -> Just (show [(shown r.landing.name, at r) | r <- rs]),
    recorded
      "once per name, location and place written"
      [ "macro allOf [] = z",
        "macro allOf (x : xs) = x + expand allOf xs",
        "y = expand allOf [1, 2, 3]"
      ]
      $ \_ rs ->
        let got = sort (names rs)
         in if got == ["+", "z"] then Nothing else Just (show got),
    recorded
      "a declaration use records its second run"
      ["macro nothingD = [d| n :: Int; n = negate 1 |]", "expand nothingD"]
      $ \_ rs -> if names rs == ["negate"] then Nothing else Just (show (names rs)),
    recorded
      "a name the use defines is not recorded"
      [ "macro nothingD = [d| helper :: Int; helper = 1; n :: Int; n = helper |]",
        "expand nothingD"
      ]
      $ \_ rs -> if null rs then Nothing else Just (show (names rs)),
    recorded
      "a use that fails keeps nothing"
      [ "macro loop x = expand loop x",
        "macro double x = negate (expand loop x)",
        "y = expand double 1"
      ]
      $ \_ rs -> if null rs then Nothing else Just (show (names rs))
  ]
  where
    names rs = [shown r.landing.name | r <- rs]
    recorded n ls check = Test ("references: own expansion: " ++ n) $ do
      r <- setup tc ls
      pure $ case r of
        Left e -> FailedWith e
        Right s -> case reverse s.uses of
          u : _ ->
            let x = expandUse s.env Set.empty u
             in maybe Passed (FailedWith . ("got " ++)) (check u x.ownLandings)
          [] -> FailedWith "no use"

-- | The references a use keeps.
resolvedNameTests :: Toolchain -> [Test]
resolvedNameTests tc =
  [ names
      "a name alone"
      ["macro c = foo", "y = expand c"]
      [("foo", WrittenValue, global mkVarOcc "foo")]
      ["foo"],
    names
      "a name in code, not one dropped"
      [ "macro drop1 _ = 1",
        "macro double x = let y = x in",
        "  negate y + expand drop1 (let q = 1 in bar q)",
        "y = expand double 1"
      ]
      [ ("negate", WrittenValue, global mkVarOcc "negate"),
        ("bar", WrittenValue, global mkVarOcc "bar")
      ]
      ["negate"]
  ]
  where
    names n ls refs want = Test ("references: resolved names: " ++ n) $ do
      r <- setup tc ls
      pure $ case r of
        Left e -> FailedWith e
        Right s -> case reverse s.uses of
          u : _ ->
            let x = expandUse (withRefs refs s).env Set.empty u
                spelled r' = occNameString (rdrNameOcc r'.name)
                got = sort (nub (map spelled x.resolvedNames))
             in if got == want then Passed else FailedWith ("got " ++ show got)
          [] -> FailedWith "no use"

-- | GeneratedNameMismatch, over the uses of a module.
mismatchTests :: Toolchain -> [Test]
mismatchTests tc =
  [ mismatches
      "a name another use generates"
      [ "macro nothingD = [d| helper :: Int; helper = 1 |]",
        "expand nothingD",
        "macro c = helper",
        "y = expand c"
      ]
      [("helper", WrittenValue, global mkVarOcc "helper")]
      [("helper", (5, 5), (3, 1))],
    mismatches
      "not a name of one use alone"
      ["macro c = helper", "y = expand c"]
      [("helper", WrittenValue, global mkVarOcc "helper")]
      [],
    mismatches
      "not the use's own name"
      [ "macro nothingD = [d| helper :: Int; helper = 1; n :: Int; n = helper |]",
        "expand nothingD"
      ]
      [("helper", WrittenValue, global mkVarOcc "helper")]
      [],
    mismatches
      "not a method binder"
      [ "macro classN T = [d|",
        "    instance Show T where",
        "      show _ = \"\"",
        "  |]",
        "expand classN Box",
        "macro nothingD = [d| show :: Int; show = 1 |]",
        "expand nothingD"
      ]
      [("show", WrittenMember (Just "Show"), global mkVarOcc "show")]
      []
  ]
  where
    mismatches n ls refs want = Test ("references: mismatch: " ++ n) $ do
      r <- setup tc ls
      pure $ case r of
        Left e -> FailedWith e
        Right s ->
          let ds = (expandModule (withRefs refs s).env s.uses mempty s.decls).diagnostics
              got =
                [ (occNameString (rdrNameOcc p.name), start p.at, start p.generatedAt)
                | GeneratedNameMismatch p <- ds
                ]
              shownAll = show got ++ " of " ++ show (map oneMessage ds)
           in if got == want && length ds == length got
                then Passed
                else FailedWith ("got " ++ shownAll)
    start sp = case sp of
      RealSrcSpan r _ -> (srcSpanStartLine r, srcSpanStartCol r)
      UnhelpfulSpan _ -> (0, 0)
