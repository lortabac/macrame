-- | Turn the events of the walk into diagnostics: reserved names,
-- misplaced @expand@ and quotations.
module Macrame.Internal.Scan
  ( -- * Scanning
    Owned (..),
    scan,
  )
where

import Data.Maybe (mapMaybe)
import GHC.Parser.Annotation (getLocA)
import GHC.Types.SrcLoc (unLoc)
import Macrame.Internal.Clause (keywordOf)
import Macrame.Internal.Diagnostic
import Macrame.Internal.Walk
  ( Context (..),
    Event (..),
    ExprUse (..),
    NameRole (..),
    Owner,
    Region (..),
    TypeUse (..),
    What (..),
    Within (..),
  )

-- | A diagnostic and what it belongs to.
data Owned = Owned {owner :: Owner, diagnostic :: Diagnostic}

-- | The diagnostics of the events. Qualified names are never reported.
--
-- @expand@ in an export list, a fixity declaration or a field name is
-- left to GHC. In expressions and types, a bare @expand@ comes as a
-- 'MalformedExpandEvent' instead.
scan :: [Event] -> [Owned]
scan = mapMaybe one
  where
    one e = Owned e.context.owner <$> diagnostic e

diagnostic :: Event -> Maybe Diagnostic
diagnostic e = case e.what of
  NameEvent role n -> case (keywordOf (unLoc n), role) of
    (Just k, Defines) -> reserved n (KeywordMisused k Defined)
    (Just k, Binds) -> reserved n (KeywordMisused k Bound)
    (Just k, LoopBinds) -> reserved n (KeywordMisused k Bound)
    (Just k, ImportsByName) -> reserved n (KeywordMisused k Imported)
    (Just MacroWord, _) -> reserved n MacroAsOrdinaryName
    _ -> Nothing
  ExprUseEvent u -> namedMacro u.macro
  TypeUseEvent u -> namedMacro u.macro
  MalformedExpandEvent s -> Just (MalformedExpand (MkMalformedExpand s))
  -- Heads and where parts get no quotation errors here: other checks
  -- own them. See Note [The walk] in "Macrame.Internal.Walk".
  QuotationEvent s ->
    quotation s <$> case (e.context.within, e.context.region) of
      (InExpandArgument, OrdinaryCode) -> Just QuotationInExpand
      (InExpandArgument, ClauseBody) -> Just QuotationInExpand
      (Free, ClauseBody) -> Just QuotationNotWholeBody
      _ -> Nothing
  where
    reserved n u = Just (ReservedName (MkReservedName (getLocA n) u))
    namedMacro n = case keywordOf (unLoc n) of
      Just k -> reserved n (KeywordMisused k NamedMacro)
      Nothing -> Nothing
    quotation s p = QuotationInMacro (MkQuotationInMacro s p)
