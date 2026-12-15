-- | Parse Haskell text in a GHC session, for tests that need syntax.
module Spec.Parse
  ( -- * Parsing
    parseModuleText,
    parseModuleFlags,
  )
where

import GHC (getSessionDynFlags, parseDynamicFlags, runGhc)
import GHC.Data.FastString (fsLit)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Hs (GhcPs, HsModule)
import GHC.Parser (parseModule)
import GHC.Parser.Lexer (ParseResult (..), initParserState, unP)
import GHC.Types.SrcLoc (mkRealSrcLoc, noLoc, unLoc)
import GHC.Utils.Logger (getLogger)
import Spec.Session (Toolchain (..))

-- | Parse a module written in a file @Test.hs@, with some extensions
-- on (like @"TemplateHaskell"@). Nothing if it doesn't parse.
parseModuleText :: Toolchain -> [String] -> String -> IO (Maybe (HsModule GhcPs))
parseModuleText tc extensions = parseModuleFlags tc (map ("-X" ++) extensions)

-- | 'parseModuleText' with any GHC flags (like @"-haddock"@).
parseModuleFlags :: Toolchain -> [String] -> String -> IO (Maybe (HsModule GhcPs))
parseModuleFlags tc flags text = runGhc (Just tc.libdir) $ do
  dflags0 <- getSessionDynFlags
  logger <- getLogger
  (dflags, _, _) <- parseDynamicFlags logger dflags0 (map noLoc flags)
  let start = mkRealSrcLoc (fsLit "Test.hs") 1 1
      st = initParserState (initParserOpts dflags) (stringToStringBuffer text) start
  pure $ case unP parseModule st of
    POk _ m -> Just (unLoc m)
    PFailed _ -> Nothing
