-- | Test plugins built on the real one.
module Spec.Plugins
  ( -- * Plugins
    definingPlugin,
    leftoverPlugin,
    removingPlugin,

    -- * Agreement of sorts
    Agree (..),
    Agreement (..),
    noAgree,
    agreePlugin,

    -- * Terms
    termsPlugin,
    heldPlugin,

    -- * Dependencies
    noDependencyPlugin,
    missingDependencyPlugin,

    -- * Modules without the plugin
    skipping,
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import GHC.Data.FastString (fsLit)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.Main (getHscEnv)
import GHC.Driver.Plugins (ParsedResult (..), Plugin (..))
import GHC.Hs (HsDecl (..), HsModule (..), HsParsedModule (..), tyClDeclLName)
import GHC.Parser (parseDeclaration)
import GHC.Parser.Lexer (ParseResult (..), initParserState, unP)
import GHC.Tc.Types (TcGblEnv (..))
import GHC.Tc.Utils.Monad (updTcRef, writeTcRef)
import GHC.Types.Name.Occurrence (OccName, occNameString)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    SrcSpan (..),
    mkRealSrcLoc,
    srcSpanStartCol,
    srcSpanStartLine,
    unLoc,
  )
import GHC.Unit.Module (Module, ModuleName, moduleName, moduleNameString)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Utils.Outputable
  ( SDoc,
    defaultSDocContext,
    hsep,
    ppr,
    showSDocOneLine,
    text,
    vcat,
    (<+>),
  )
import Macrame (plugin)
import Macrame.Internal.Clause (Collection (..), Definition (..), collect)
import Macrame.Internal.Resolve (segments)
import Macrame.Internal.Scan (Owned (..))
import Macrame.Internal.Scope (Entity (..))
import Macrame.Internal.Signature
  ( Imported (..),
    Macros (..),
    Reading (..),
    ReadyMacro (..),
    Verdict (..),
    emptyKnown,
    gather,
    importedMacroSort,
    readModule,
    readShape,
  )
import Macrame.Internal.Sort (MacroSort, ShapeDecl (..), Tag (..), pprMacroSort, pprSort)
import Macrame.Internal.Tags (newTagTable, tagContext)
import Macrame.Internal.Term (pprTerm)
import Macrame.Internal.Uses (CheckedUses (..), ReadUses (..), checkUses, readUses)
import Macrame.Internal.Walk (walk)
import Spec.Samples (nameOf)

-- | The plugin, plus a declaration @data Gen = Gen@ added to each
-- module after the plugin ran. It stands for code the plugin can't see
-- that defines a name, like a Template Haskell splice. The declaration
-- is placed in a file of its own, @<generated>@.
definingPlugin :: Plugin
definingPlugin =
  plugin
    { parsedResultAction = \opts ms r -> do
        r' <- parsedResultAction plugin opts ms r
        pure (addGen ms r')
    }

-- | 'definingPlugin' without its renamer hook, so every name is
-- compared after typechecking.
leftoverPlugin :: Plugin
leftoverPlugin = definingPlugin {renamedResultAction = \_ env g -> pure (env, g)}

-- | The plugin, with the type declaration of the name given dropped
-- from each module after the plugin ran. GHC then can't find a type the
-- plugin found.
removingPlugin :: OccName -> Plugin
removingPlugin o =
  plugin
    { parsedResultAction = \opts ms r -> do
        r' <- parsedResultAction plugin opts ms r
        let hpm = r'.parsedResultModule
            L l m = hpm.hpm_module
            kept = filter (not . declares . unLoc) m.hsmodDecls
        pure r' {parsedResultModule = hpm {hpm_module = L l m {hsmodDecls = kept}}}
    }
  where
    declares d = case d of
      TyClD _ t -> rdrNameOcc (unLoc (tyClDeclLName t)) == o
      _ -> False

addGen :: ModSummary -> ParsedResult -> ParsedResult
addGen ms r = case unP parseDeclaration st of
  POk _ d ->
    r {parsedResultModule = hpm {hpm_module = L l m {hsmodDecls = m.hsmodDecls ++ [d]}}}
  PFailed _ -> r
  where
    hpm = r.parsedResultModule
    L l m = hpm.hpm_module
    st =
      initParserState
        (initParserOpts ms.ms_hspp_opts)
        (stringToStringBuffer "data Gen = Gen")
        (mkRealSrcLoc (fsLit "<generated>") 1 1)

-- | What 'agreePlugin' keeps between modules.
data Agree = Agree
  { -- | The module Defs, once read.
    defs :: Maybe Module,
    -- | The sorts read from the syntax of Defs, by macro.
    sorts :: Map OccName MacroSort,
    -- | The shapes they reach.
    shapes :: Map Entity ShapeDecl,
    -- | Each sort and shape compared, in User.
    agreements :: [Agreement]
  }

-- | A sort or shape read from syntax and from the interface.
data Agreement = Agreement
  { -- | The macro or the shape.
    name :: String,
    -- | Whether both sides are equal.
    same :: Bool,
    -- | Both sides, shown.
    sides :: String
  }

-- | Nothing read yet.
noAgree :: Agree
noAgree = Agree {defs = Nothing, sorts = Map.empty, shapes = Map.empty, agreements = []}

-- | The plugin, plus a check. In module Defs it keeps the sorts and
-- shapes read from syntax. In module User it reads them again from the
-- interfaces, and records whether both sides are equal.
agreePlugin :: IORef Agree -> Plugin
agreePlugin ref =
  plugin
    { parsedResultAction = \opts ms r -> do
        env <- getHscEnv
        let L _ m = r.parsedResultModule.hpm_module
        case moduleNameString (moduleName ms.ms_mod) of
          "Defs" -> do
            let c = collect m.hsmodDecls
            reading <- liftIO (readModule env ms m c (segments c.decls))
            liftIO . modifyIORef' ref $ \a ->
              a
                { defs = Just ms.ms_mod,
                  sorts =
                    Map.fromList
                      [(rm.definition.name, rm.sort) | rm <- reading.macros.ready],
                  shapes = reading.macros.shapes
                }
          "User" -> do
            a <- liftIO (readIORef ref)
            let start = emptyKnown ms.ms_mod
            found <- liftIO (compareAll env start a)
            liftIO (modifyIORef' ref (\x -> x {agreements = found}))
          _ -> pure ()
        parsedResultAction plugin opts ms r
    }
  where
    compareAll env start a = case a.defs of
      Nothing -> pure []
      Just home -> do
        ms <- mapM (oneMacro env start home) (Map.toList a.sorts)
        ss <- mapM (oneShape env start) (Map.toList a.shapes)
        pure (ms ++ ss)
    oneMacro env start home (o, fromSyntax) = do
      imported <- importedMacroSort env (const Nothing) start Entity {home, occ = o}
      pure $ case imported.verdict of
        Readable fromIface ->
          agreement
            (occNameString o)
            (fromSyntax == fromIface)
            (pprMacroSort fromSyntax)
            (pprMacroSort fromIface)
        _ -> unreadable (occNameString o) (pprMacroSort fromSyntax)
    oneShape env start (e, fromSyntax) = do
      known <- gather env start [e]
      pure $ case readShape known Nothing e of
        Readable fromIface ->
          agreement
            (occNameString e.occ)
            (fromSyntax == fromIface)
            (pprShape fromSyntax)
            (pprShape fromIface)
        _ -> unreadable (occNameString e.occ) (pprShape fromSyntax)
    unreadable n s = agreement n False s (text "unreadable")
    agreement n ok s i =
      Agreement
        { name = n,
          same = ok,
          sides = oneLine (vcat [text "syntax:" <+> s, text "interface:" <+> i])
        }
    oneLine = showSDocOneLine defaultSDocContext

pprShape :: ShapeDecl -> SDoc
pprShape d =
  ppr d.name.occ <+> hsep [ppr t.name.occ <+> hsep (map pprSort t.fields) | t <- d.tags]

-- | The plugin, plus a record of the outermost uses of each module, as
-- the plugin reads them: a line per use, per shape of its tags and per
-- error.
termsPlugin :: IORef [String] -> Plugin
termsPlugin ref =
  plugin
    { parsedResultAction = \opts ms r -> do
        env <- getHscEnv
        let L _ m = r.parsedResultModule.hpm_module
            c = collect m.hsmodDecls
            split = segments c.decls
        reading <- liftIO (readModule env ms m c split)
        table <- liftIO (newTagTable reading)
        let cx = tagContext env ms reading split c.decls
        used <- liftIO (readUses cx table (walk m))
        let lines' =
              ["use: " ++ oneLine (pprTerm t) | t <- used.uses]
                ++ sort ["shape: " ++ oneLine (pprShape d) | d <- Map.elems used.shapes]
                ++ ["error: " ++ nameOf o.diagnostic | o <- used.diagnostics]
        liftIO (modifyIORef' ref (++ lines'))
        parsedResultAction plugin opts ms r
    }
  where
    oneLine = showSDocOneLine defaultSDocContext

-- | The plugin, plus a record of the outermost uses whose check is
-- blocked, as line:column. No suspended macro and no held use is given:
-- the check alone blocks them.
heldPlugin :: IORef [String] -> Plugin
heldPlugin ref =
  plugin
    { parsedResultAction = \opts ms r -> do
        env <- getHscEnv
        let L _ m = r.parsedResultModule.hpm_module
            c = collect m.hsmodDecls
            split = segments c.decls
        reading <- liftIO (readModule env ms m c split)
        table <- liftIO (newTagTable reading)
        let cx = tagContext env ms reading split c.decls
        used <- liftIO (readUses cx table (walk m))
        checked <-
          liftIO (checkUses cx table ms reading.macros c.groups mempty [] c.decls used)
        let at s = case s of
              RealSrcSpan p _ ->
                show (srcSpanStartLine p) ++ ":" ++ show (srcSpanStartCol p)
              UnhelpfulSpan _ -> "?"
        liftIO (modifyIORef' ref (++ map at checked.held))
        parsedResultAction plugin opts ms r
    }

-- | The plugin, with every file dependency dropped after its
-- typechecker hook: a user of another module's macros is then not
-- compiled again when they change.
noDependencyPlugin :: Plugin
noDependencyPlugin =
  plugin
    { typeCheckResultAction = \opts ms env -> do
        env' <- typeCheckResultAction plugin opts ms env
        writeTcRef env'.tcg_dependent_files []
        pure env'
    }

-- | The plugin, with a dependency on a file that does not exist added
-- to every module.
missingDependencyPlugin :: Plugin
missingDependencyPlugin =
  plugin
    { typeCheckResultAction = \opts ms env -> do
        env' <- typeCheckResultAction plugin opts ms env
        updTcRef env'.tcg_dependent_files ("Missing.hs" :)
        pure env'
    }

-- | A plugin that does nothing for one module, as if that module were
-- compiled without it.
skipping :: ModuleName -> Plugin -> Plugin
skipping name p =
  p
    { parsedResultAction = \opts ms r ->
        if moduleName ms.ms_mod == name
          then pure r
          else parsedResultAction p opts ms r,
      renamedResultAction = \opts env g ->
        if moduleName env.tcg_mod == name
          then pure (env, g)
          else renamedResultAction p opts env g,
      typeCheckResultAction = \opts ms env ->
        if moduleName ms.ms_mod == name
          then pure env
          else typeCheckResultAction p opts ms env
    }
