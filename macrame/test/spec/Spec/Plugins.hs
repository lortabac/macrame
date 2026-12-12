-- MonoLocalBinds: swap matches on Refl, a GADT, and GHC warns without it.
{-# LANGUAGE MonoLocalBinds #-}

-- | Test plugins built on the real one.
module Spec.Plugins
  ( -- * Plugins
    definingPlugin,
    leftoverPlugin,

    -- * Agreement of sorts
    Agree (..),
    Agreement (..),
    noAgree,
    agreePlugin,

    -- * Terms
    termsPlugin,

    -- * Checks only
    checkOnlyPlugin,
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Data (Data, gmapT)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Typeable (eqT, (:~:) (..))
import GHC.Builtin.Types (unitTyCon)
import GHC.Data.FastString (fsLit)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.Main (getHscEnv)
import GHC.Driver.Plugins (ParsedResult (..), Plugin (..))
import GHC.Hs
  ( GhcPs,
    HsDecl (..),
    HsExpr (..),
    HsModule (..),
    HsParsedModule (..),
    HsType (..),
    HsUntypedSplice (..),
    LHsDecl,
    LHsExpr,
    LHsType,
    PromotionFlag (..),
    SpliceDecl (..),
    SpliceDecoration (..),
    noExtField,
  )
import GHC.Parser (parseDeclaration)
import GHC.Parser.Annotation (noAnn, noAnnSrcSpan)
import GHC.Parser.Lexer (ParseResult (..), initParserState, unP)
import GHC.Plugins (PsMessages (..))
import GHC.Types.Error (isEmptyMessages)
import GHC.Types.Name.Occurrence (OccName, mkVarOcc, occNameString)
import GHC.Types.Name.Reader (getRdrName, mkRdrQual)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, mkRealSrcLoc)
import GHC.Unit.Module (Module, mkModuleName, moduleName, moduleNameString)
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
import Macrame.Internal.Reader (stripPar)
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
import Macrame.Internal.Term (noSyntaxInside, pprTerm)
import Macrame.Internal.Uses (ReadUses (..), readUses)
import Macrame.Internal.Walk (ExprUse (..), TypeUse (..), exprUse, typeUse, walk)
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
      imported <- importedMacroSort env start Entity {home, occ = o}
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

-- | The plugin, then, when it reported no error, each outermost use
-- swapped for something GHC compiles: @undefined@ in an expression,
-- @()@ in a type. A bare line that is a use is dropped, at the top
-- level or in a @[d| |]@. Used for positive fixtures, until uses are
-- expanded.
--
-- A fixture for it needs the implicit Prelude, with @undefined@ in it.
checkOnlyPlugin :: Plugin
checkOnlyPlugin =
  plugin
    { parsedResultAction = \opts ms r -> do
        r' <- parsedResultAction plugin opts ms r
        pure $
          if isEmptyMessages r'.parsedResultMessages.psErrors
            then swapUses r'
            else r'
    }

swapUses :: ParsedResult -> ParsedResult
swapUses r = r {parsedResultModule = hpm {hpm_module = L l m'}}
  where
    m' = m {hsmodDecls = swap m.hsmodDecls}
    hpm = r.parsedResultModule
    L l m = hpm.hpm_module

-- | Swap the uses anywhere in the module, with a generic walk, top
-- down. A use is not walked into.
swap :: forall a. (Data a) => a -> a
swap x
  | Just Refl <- eqT @a @(LHsExpr GhcPs), Just u <- exprUse x = undefinedAt u.at
  | Just Refl <- eqT @a @(LHsType GhcPs), Just u <- typeUse x = unitAt u.at
  | Just Refl <- eqT @a @[LHsDecl GhcPs] = map swap (filter (not . isUseLine) x)
  | noSyntaxInside x = x
  | otherwise = gmapT swap x

undefinedAt :: SrcSpan -> LHsExpr GhcPs
undefinedAt at =
  L
    (noAnnSrcSpan at)
    ( HsVar
        noExtField
        (L (noAnnSrcSpan at) (mkRdrQual (mkModuleName "Prelude") (mkVarOcc "undefined")))
    )

unitAt :: SrcSpan -> LHsType GhcPs
unitAt at =
  L (noAnnSrcSpan at) (HsTyVar noAnn NotPromoted (L (noAnnSrcSpan at) unit))
  where
    unit = getRdrName unitTyCon

-- | Whether a declaration is a bare line that is a use, as in
-- "Macrame.Internal.Uses". Such a line has no stand-in: it is dropped.
isUseLine :: LHsDecl GhcPs -> Bool
isUseLine d = case d of
  L _ (SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ e)) BareSplice))
    | Just _ <- exprUse (stripPar e) -> True
  _ -> False
