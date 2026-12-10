-- | Test plugins built on the real one.
module Spec.Plugins
  ( -- * Plugins
    definingPlugin,
    leftoverPlugin,
  )
where

import GHC.Data.FastString (fsLit)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.Plugins (ParsedResult (..), Plugin (..))
import GHC.Hs (HsModule (..), HsParsedModule (..))
import GHC.Parser (parseDeclaration)
import GHC.Parser.Lexer (ParseResult (..), initParserState, unP)
import GHC.Types.SrcLoc (GenLocated (..), mkRealSrcLoc)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import Macrame (plugin)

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
