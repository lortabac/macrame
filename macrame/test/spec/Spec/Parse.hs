-- | Parse Haskell text in a GHC session, for tests that need syntax.
module Spec.Parse
  ( -- * Parsing
    parseModuleText,
    parseModuleFlags,
    parseDeclarationText,
  )
where

import GHC (getSessionDynFlags, parseDynamicFlags, runGhc)
import GHC.Data.FastString (fsLit)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Hs (GhcPs, HsDecl, HsModule)
import GHC.Parser (parseDeclaration, parseModule)
import GHC.Parser.Lexer
  ( P,
    ParseResult (..),
    getPsErrorMessages,
    initParserState,
    unP,
  )
import GHC.Types.Error (isEmptyMessages)
import GHC.Types.SrcLoc (GenLocated, mkRealSrcLoc, noLoc, unLoc)
import GHC.Utils.Logger (getLogger)
import Spec.Session (Toolchain (..))

-- | Parse a module written in a file @Test.hs@, with some extensions
-- on (like @"TemplateHaskell"@). Nothing if it doesn't parse.
parseModuleText :: Toolchain -> [String] -> String -> IO (Maybe (HsModule GhcPs))
parseModuleText tc extensions = parseModuleFlags tc (map ("-X" ++) extensions)

-- | 'parseModuleText' with any GHC flags (like @"-haddock"@).
parseModuleFlags :: Toolchain -> [String] -> String -> IO (Maybe (HsModule GhcPs))
parseModuleFlags = parseWith parseModule

-- | 'parseModuleText' for one declaration, parsed as the plugin parses
-- a stored clause.
parseDeclarationText :: Toolchain -> [String] -> String -> IO (Maybe (HsDecl GhcPs))
parseDeclarationText tc extensions =
  parseWith parseDeclaration tc (map ("-X" ++) extensions)

-- | Run a parser with some GHC flags. GHC can record an error and go
-- on: that is Nothing too.
parseWith :: P (GenLocated l a) -> Toolchain -> [String] -> String -> IO (Maybe a)
parseWith parser tc flags text = runGhc (Just tc.libdir) $ do
  dflags0 <- getSessionDynFlags
  logger <- getLogger
  (dflags, _, _) <- parseDynamicFlags logger dflags0 (map noLoc flags)
  let start = mkRealSrcLoc (fsLit "Test.hs") 1 1
      st = initParserState (initParserOpts dflags) (stringToStringBuffer text) start
  pure $ case unP parser st of
    POk st' x | isEmptyMessages (getPsErrorMessages st') -> Just (unLoc x)
    _ -> Nothing
