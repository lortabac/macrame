-- | Tests of the stored macro tables.
module Spec.Table
  ( -- * Tests
    tableTests,
    recompileTests,

    -- * Samples
    sample,
    empty,

    -- * Copies of fixtures
    Copy (..),
    inCopy,
  )
where

import Control.Monad (filterM)
import Data.Foldable (toList)
import Data.List (isInfixOf, nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import GHC (getSessionDynFlags, parseDynamicFlags, runGhc)
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Data.FastString (fsLit)
import GHC.Driver.DynFlags (DynFlags (..))
import GHC.Driver.Plugins (Plugin)
import GHC.Hs (GhcPs, HsModule (..))
import GHC.Types.Annotations (mkAnnEnv)
import GHC.Types.Name.Occurrence (mkDataOcc, mkTcOcc, mkVarOcc, occNameString)
import GHC.Types.Name.Reader (RdrName, mkRdrQual, mkRdrUnqual)
import GHC.Types.SrcLoc (SrcSpan, mkSrcLoc, mkSrcSpan, noLoc)
import GHC.Unit.Module (Module, mkModule, mkModuleName, stringToUnit)
import GHC.Utils.Logger (getLogger)
import Macrame (plugin)
import Macrame.Internal.Clause
  ( Collection (..),
    Definition (..),
    Group (..),
    Status (..),
    collect,
  )
import Macrame.Internal.Resolve (Resolved (..), Segment (..))
import Macrame.Internal.Scope (Entity (..), Resolution (..))
import Macrame.Internal.Table
  ( EntitySpace (..),
    NameSpaceTag (..),
    Ready (..),
    Stored (..),
    StoredClause (..),
    StoredEntity (..),
    StoredMacro (..),
    StoredName (..),
    StoredReference (..),
    StoredResolution (..),
    WrittenSpace (..),
    annotation,
    decode,
    encode,
    formatNumber,
    fromAnnotations,
    storedExtensions,
    tableOf,
    withExtensions,
    withReferences,
  )
import Spec.Fixture (Fixture (..), loadFixture)
import Spec.Parse (parseModuleText)
import Spec.Plugins (missingDependencyPlugin, noDependencyPlugin)
import Spec.Session
  ( Captured (..),
    SessionError (..),
    Toolchain (..),
    compileWith,
    showSessionError,
  )
import Spec.Test (Test (..), Verdict (..))
import System.Directory
  ( copyFile,
    createDirectoryIfMissing,
    doesFileExist,
    removePathForcibly,
  )
import System.FilePath (takeDirectory, (</>))

-- | All tests of tables.
tableTests :: Toolchain -> [Test]
tableTests tc =
  [ pureTest "table: encode and decode" $ decode (encode sample) == Just sample,
    pureTest "table: an empty table round trips" $ decode (encode empty) == Just empty,
    pureTest "table: through an annotation" $
      fromAnnotations (mkAnnEnv [annotation lib sample]) lib == Just sample,
    pureTest "table: no annotation, no table" $
      fromAnnotations (mkAnnEnv [annotation other sample]) lib == Nothing,
    pureTest "table: another format number reads as none" $
      decode ["macrame-table " ++ show (formatNumber + 1), show sample] == Nothing,
    pureTest "table: an older format number reads as none" $
      decode ["macrame-table " ++ show (formatNumber - 1), show sample] == Nothing,
    pureTest "table: references go to their clause" $
      let x = StoredEntity "main" "Lib" "x" ValueSpace
          refs = [StoredReference "x" WrittenValue (Refers x)]
          s = withReferences (Map.fromList [(("pick", 0), refs)]) sample
          refsOf n t = [map (.references) (toList m.clauses) | m <- t.macros, m.name == n]
       in refsOf "pick" s == [[refs]] && refsOf "swap" s == refsOf "swap" sample,
    pureTest "table: garbage reads as none" $
      decode ["macrame-table " ++ show formatNumber, "Stored {"] == Nothing
        && decode [] == Nothing,
    Test "table: extensions round trip" $ do
      d <- flags ["LambdaCase", "NoImplicitPrelude", "CPP"]
      let back = withExtensions (storedExtensions d) d {extensionFlags = EnumSet.empty}
      pure $
        if EnumSet.toList back.extensionFlags == EnumSet.toList d.extensionFlags
          then Passed
          else FailedWith (unwords (storedExtensions back)),
    Test "table: the exact text of each clause" $ do
      found <- parseModuleText tc [] source
      pure $ case found of
        Nothing -> FailedWith "no parse"
        Just m ->
          let got = tableOf ["X"] (Just source) (ready m) resolved
           in if got == Stored {extensions = ["X"], macros = expected}
                then Passed
                else FailedWith (show got),
    Test "table: a module with no macro has an empty table" $ do
      found <- parseModuleText tc [] "module Test where\nx :: Int\nx = 1\n"
      pure $ case found of
        Nothing -> FailedWith "no parse"
        Just m -> case tableOf [] (Just "") (ready m) [] of
          Stored {macros = []} -> Passed
          got -> FailedWith (show got)
  ]
  where
    -- A check with no GHC session. On failure, the test's name says
    -- what was compared.
    pureTest n ok = Test n (pure (if ok then Passed else FailedWith ("not so: " ++ n)))
    flags xs = runGhc (Just tc.libdir) $ do
      d0 <- getSessionDynFlags
      logger <- getLogger
      (d, _, _) <- parseDynamicFlags logger d0 (map (noLoc . ("-X" ++)) xs)
      pure d
    ready :: HsModule GhcPs -> [Ready]
    ready m =
      -- pick is the incomplete one.
      [ Ready {definition = d, complete = occNameString d.name /= "pick"}
      | Group {status = Checked d} <- (collect m.hsmodDecls).groups
      ]
    -- Names inside the first clause of pick, one outside any clause.
    -- The type name, as after descOf, is not stored.
    resolved =
      [ resolvedAt (spanAt 10 5 10 8) (mkRdrUnqual opt) (Entity lib opt),
        resolvedAt (spanAt 9 5 9 6) (mkRdrUnqual typeX) (Entity lib typeX),
        resolvedAt (spanAt 10 11 10 17) (mkRdrQual (mkModuleName "L") swap) swapE,
        resolvedAt (spanAt 3 1 3 5) (mkRdrUnqual (mkVarOcc "swap")) swapE
      ]
    opt = mkDataOcc "Opt"
    typeX = mkTcOcc "X"
    swap = mkVarOcc "swap"
    swapE = Entity lib swap
    expected =
      [ StoredMacro
          { name = "swap",
            complete = True,
            clauses =
              StoredClause
                { file = "Test.hs",
                  line = 5,
                  col = 1,
                  text = "macro swap (a, b) = (b, a)",
                  names = [],
                  references = []
                }
                :| []
          },
        StoredMacro
          { name = "pick",
            complete = False,
            clauses =
              StoredClause
                { file = "Test.hs",
                  line = 8,
                  col = 1,
                  text = "macro pick x =\n  ( x\n  , Opt , L.swap )",
                  names =
                    [ StoredName "Opt" DataSpace "main" "Lib" "Opt",
                      StoredName "L.swap" VarSpace "main" "Lib" "swap"
                    ],
                  references = []
                }
                :| [ StoredClause
                       { file = "Test.hs",
                         line = 11,
                         col = 1,
                         text = "macro pick\ty = y",
                         names = [],
                         references = []
                       }
                   ]
          }
      ]

-- | A module with a non-ASCII comment before its clauses, a clause
-- over three lines, and a tab.
source :: String
source =
  unlines
    [ "module Test where",
      "-- ünïcödé ✓",
      "swap :: Macro ((Expr, Expr) -> Expr)",
      "-- ✓✓",
      "macro swap (a, b) = (b, a)",
      "",
      "pick :: Macro (Expr -> Expr)",
      "macro pick x =",
      "  ( x",
      "  , Opt , L.swap )",
      "macro pick\ty = y"
    ]

-- | A resolved name.
resolvedAt :: SrcSpan -> RdrName -> Entity -> Resolved
resolvedAt s r e =
  MkResolved {name = r, at = s, segment = Segment 1, found = Found e, fallback = Nothing}

-- | A span of Test.hs, from line and column to line and column.
spanAt :: Int -> Int -> Int -> Int -> SrcSpan
spanAt l1 c1 l2 c2 = mkSrcSpan (mkSrcLoc f l1 c1) (mkSrcLoc f l2 c2)
  where
    f = fsLit "Test.hs"

lib, other :: Module
lib = mkModule (stringToUnit "main") (mkModuleName "Lib")
other = mkModule (stringToUnit "main") (mkModuleName "Other")

-- | A table with odd text: several lines, a tab, non-ASCII.
sample :: Stored
sample =
  Stored
    { extensions = ["LambdaCase", "TemplateHaskellQuotes"],
      macros =
        [ StoredMacro
            { name = "swap",
              complete = True,
              clauses =
                StoredClause
                  { file = "src/Lib.hs",
                    line = 12,
                    col = 1,
                    text = "macro swap (a, b) =\n\t(b, a) -- ✓ ü",
                    names = [StoredName "L.swap" VarSpace "main" "Lib" "swap"],
                    references =
                      [ refers "Map.insert" WrittenValue "insert" ValueSpace,
                        refers "size" (WrittenField (Just "R")) "size" (FieldSpace "R"),
                        refers "T" WrittenType "T" TypeSpace,
                        refers "T" WrittenConstructor "T" ConstructorSpace,
                        refers "x" (WrittenField Nothing) "x" (FieldSpace "S"),
                        StoredReference "insert" WrittenValue $
                          AmbiguousAmong
                            (entity "insert" ValueSpace)
                            (setInsert :| [])
                      ]
                  }
                  :| []
            },
          StoredMacro
            { name = "pick",
              complete = False,
              clauses =
                StoredClause
                  { file = "Lib.hs",
                    line = 3,
                    col = 1,
                    text = "macro pick x = x",
                    names = [],
                    references = []
                  }
                  :| []
            }
        ]
    }
  where
    entity o = StoredEntity "containers" "Data.Map" o
    refers w sp o es = StoredReference w sp (Refers (entity o es))
    setInsert = StoredEntity "containers" "Data.Set" "insert" ValueSpace

empty :: Stored
empty = Stored {extensions = [], macros = []}

{- Note [Recompilation tests]

Each test copies a fixture's modules to a directory of its own and
compiles them several times, in fresh sessions that share the build
dir, as successive builds do. GHC decides what to compile again from
the files and the interfaces in it. Between two builds a test may edit
a module. parsedModules counts the modules the plugin saw, so the
modules compiled again.

-fbyte-code compiles a changed module to bytecode and writes no
interface file, as GHCi does; an unchanged module keeps its object
file.
-}

-- | Recompilation tests. See Note [Recompilation tests].
recompileTests :: Toolchain -> FilePath -> FilePath -> [Test]
recompileTests tc root buildRoot =
  let copy = inCopy tc root buildRoot
   in [ Test "recompile: nothing changed" $
          copy "tables/imported" "recomp-1" [] $ \cp -> do
            _ <- cp.build plugin []
            second <- cp.build plugin []
            -- Nothing.
            pure (compiled 0 second),
        Test "recompile: an edited body recompiles the user" $
          copy "tables/imported" "recomp-2" [] $ \cp -> do
            _ <- cp.build plugin []
            cp.edit "Lib.hs" "x = x + x" "x = x * 2"
            second <- cp.build plugin []
            -- Lib and Use.
            pure $ case compiled 2 second of
              Passed
                | any ("c = ((x * 2) * 2)" `isInfixOf`) (outputOf second) -> Passed
                | otherwise ->
                    FailedWith ("old clause used: " ++ unlines (outputOf second))
              failed -> failed,
        Test "recompile: without the dependency the user is stale" $
          copy "tables/imported" "recomp-3" [] $ \cp -> do
            _ <- cp.build noDependencyPlugin []
            cp.edit "Lib.hs" "x = x + x" "x = x * 2"
            second <- cp.build noDependencyPlugin []
            -- Lib only: Use is stale.
            pure (compiled 1 second),
        Test "recompile: a stale interface does not hide a source edit" $
          copy "tables/imported" "recomp-4" [] $ \cp -> do
            _ <- cp.build plugin []
            cp.edit "Lib.hs" "x = x + x" "x = x * 2"
            second <- cp.build plugin ["-fbyte-code"]
            -- Lib and Use.
            pure (compiled 2 second),
        Test "recompile: a change two imports away reaches every user" $
          copy "tables/helper-chain" "recomp-5" [user2] $ \cp -> do
            _ <- cp.build plugin []
            cp.edit "H.hs" "x * 2" "x * 3"
            bytecode <- cp.build plugin ["-fbyte-code"]
            -- H, L, U and U2.
            pure (compiled 4 bytecode),
        Test "recompile: a change two imports away, in a batch build" $
          copy "tables/helper-chain" "recomp-6" [user2] $ \cp -> do
            _ <- cp.build plugin []
            cp.edit "H.hs" "x * 2" "x * 3"
            second <- cp.build plugin []
            -- H, L, U and U2.
            pure (compiled 4 second),
        Test "recompile: a shape changed in a third module reaches the user" $
          copy "tables/shape-elsewhere" "recomp-8" [] $ \cp -> do
            _ <- cp.build plugin []
            -- The use no longer fits: 1 stands where the shape now wants a
            -- constructor. U must be checked again and fail.
            cp.edit "T.hs" "Desc Con Expr" "Desc Expr Con"
            second <- cp.build plugin ["-fbyte-code"]
            pure $ case second of
              Right c
                | not c.allCompiled,
                  any ("U.hs" `isInfixOf`) c.diagnostics ->
                    Passed
                | otherwise ->
                    FailedWith
                      ( "U was not checked again; compiled "
                          ++ show c.parsedModules
                          ++ " modules"
                      )
              Left e -> FailedWith ("session failed: " ++ showSessionError e),
        Test "recompile: users of a cached macro depend on the same files" $
          copy "tables/cached-types" "recomp-9" [] $ \cp -> do
            _ <- cp.build plugin []
            cp.edit "T.hs" "n = 1" "n = 2"
            second <- cp.build plugin ["-fbyte-code"]
            -- T and L. U1 and U2 read T's shape only through L's bodies, which
            -- L checks again: neither depends on T, whichever read L first.
            pure (compiled 2 second),
        Test "recompile: a SOURCE import does not depend on the module itself" $
          copy "tables/source-shape" "recomp-10" [] $ \cp -> do
            _ <- cp.build plugin []
            cp.edit "A.hs" "f = 1" "f = 2"
            _ <- cp.build plugin []
            third <- cp.build plugin []
            -- Nothing: B depends on A.hs-boot, which did not change.
            pure (compiled 0 third),
        Test "recompile: a dependency that does not exist fails the build" $
          copy "tables/imported" "recomp-7" [] $ \cp -> do
            r <- cp.build missingDependencyPlugin []
            pure $ case r of
              Left (GhcCrash e) | missing e -> Passed
              Right c | not c.allCompiled, any missing c.diagnostics -> Passed
              _ -> FailedWith "the build did not fail on Missing.hs"
      ]
  where
    -- A second user of L, for helper-chain.
    user2 =
      ( "U2.hs",
        unlines
          [ "module U2 (u2) where",
            "import L (pub)",
            "u2 :: Int",
            "u2 = expand pub 2"
          ]
      )
    -- The modules compiled, from a session that must have succeeded.
    compiled n r = case r of
      Left e -> FailedWith ("session failed: " ++ showSessionError e)
      Right c
        | not c.allCompiled -> FailedWith ("build failed: " ++ unlines c.diagnostics)
        | c.parsedModules == n -> Passed
        | otherwise ->
            FailedWith
              ("compiled " ++ show c.parsedModules ++ " modules, not " ++ show n)
    outputOf = either (const []) (.output)
    missing = ("Missing.hs" `isInfixOf`)

-- | Copy a fixture and its extra modules, then run the test with a
-- way to build them all with a plugin and extra flags. An extra module
-- with the name of one of the fixture replaces it.
inCopy ::
  Toolchain ->
  -- | Fixture root.
  FilePath ->
  -- | Where tests build.
  FilePath ->
  -- | Fixture name.
  String ->
  -- | Subdirectory of the build root.
  String ->
  [(FilePath, String)] ->
  (Copy -> IO Verdict) ->
  IO Verdict
inCopy tc root buildRoot name sub extra k = do
  f <- loadFixture tc.ghcMajor root name
  let base = buildRoot </> sub
      src = base </> "src"
      out = base </> "build"
  createDirectoryIfMissing True out
  -- The modules and their boot files, if any.
  boots <- filterM (doesFileExist . (f.dir </>)) [m ++ "-boot" | m <- f.modules]
  let files = f.modules ++ boots
  mapM_ (\m -> createDirectoryIfMissing True (takeDirectory (src </> m))) files
  mapM_ (\m -> copyFile (f.dir </> m) (src </> m)) files
  mapM_ (\(m, t) -> writeFile (src </> m) t) extra
  let modules = nub (f.modules ++ map fst extra)
      build p flags = compileWith p tc src out (f.flags ++ flags) modules
      edit m old new = do
        t <- readFile (src </> m)
        -- Read it all before writing over it.
        length t `seq` writeFile (src </> m) (replace old new t)
  v <- k Copy {build, edit}
  removePathForcibly base
  pure v

-- | A copy of a fixture, for a recompilation test.
data Copy = Copy
  { -- | Build every module, with a plugin and extra flags.
    build :: Plugin -> [String] -> IO (Either SessionError Captured),
    -- | Replace some text in a module.
    edit :: FilePath -> String -> String -> IO ()
  }

-- | Replace the first occurrence of a string.
replace :: String -> String -> String -> String
replace old new t = case t of
  [] -> []
  c : rest
    | take (length old) t == old -> new ++ drop (length old) t
    | otherwise -> c : replace old new rest
