-- | Unit tests of regrouping equations. The input is parsed from text,
-- one declaration per element, each with its origin.
module Spec.Regroup
  ( -- * Tests
    regroupTests,
  )
where

import Data.List (intercalate)
import GHC.Hs
  ( GRHS (..),
    GhcPs,
    HsBindLR (..),
    HsDecl (..),
    HsExpr (..),
    HsLocalBindsLR (..),
    HsModule (..),
    HsValBindsLR (..),
    LHsBinds,
    LHsDecl,
    LHsExpr,
    LSig,
    Match (..),
    MatchGroup (..),
  )
import GHC.Parser.Annotation (getLocA)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import Language.Haskell.Syntax.Extension (noExtField)
import Macrame.Internal.Compat (bindsList, rhsList)
import Macrame.Internal.Regroup
  ( Origin (..),
    Sourced (..),
    markApart,
    regroupBinds,
    regroupDecls,
  )
import Spec.Parse (parseModuleFlags)
import Spec.Session (Toolchain)
import Spec.Test (Test (..), Verdict (..))

-- | All regrouping tests. Each output declaration is shown as its name
-- and its number of equations, or as @doc@.
regroupTests :: Toolchain -> [Test]
regroupTests tc =
  [ regroups tc "generated and written are joined" [g "f C = 1", w "f _ = 2"] ["f/2"],
    regroups tc "written and written are not" [w "f C = 1", w "f _ = 2"] ["f/1", "f/1"],
    regroups
      tc
      "generated, written, generated give one binding"
      [g "f A = 1", w "f B = 2", g "f C = 3"]
      ["f/3"],
    regroups
      tc
      "a first equation without arguments is not joined"
      [g "f = 1", w "f = 2"]
      ["f/1", "f/1"],
    regroups
      tc
      "a first equation with arguments is joined with one without"
      [g "f x = 1", w "f = 2"]
      ["f/2"],
    regroups tc "other names are not joined" [g "f C = 1", w "h _ = 2"] ["f/1", "h/1"],
    regroups
      tc
      "a doc between joined equations is dropped"
      [g "f C = 1", w "-- | Doc.", w "f _ = 2"]
      ["f/2"],
    regroups
      tc
      "a doc between equations not joined stays"
      [g "f C = 1", w "-- | Doc.", w "h _ = 2"]
      ["f/1", "doc", "h/1"],
    regroups
      tc
      "a generated binding with two equations takes more"
      [g "f A = 1\nf B = 2", w "f _ = 3"]
      ["f/3"],
    regroups
      tc
      "no generated element: unchanged"
      [w "f C = 1", w "-- | Doc.", w "f _ = 2", w "data T = T"]
      ["f/1", "doc", "f/1", "other"],
    regroupsBinds
      tc
      "bindings next to each other are joined"
      ["f C = 1", "sep_ = ()", "f _ = 2", "h _ = 3"]
      ["f/2", "h/1"],
    regroupsBinds
      tc
      "a signature between bindings keeps them apart"
      ["f C = 1", "f :: Int -> Int", "f _ = 2"]
      ["f/1", "f/1"],
    regroupsBinds
      tc
      "a pragma between bindings keeps them apart"
      ["f C = 1", "{-# INLINE f #-}", "f _ = 2"]
      ["f/1", "f/1"],
    regroupsBinds
      tc
      "a signature before both bindings does not"
      ["f :: Int -> Int", "f C = 1", "sep_ = ()", "f _ = 2"]
      ["f/2"]
  ]
  where
    g = Sourced Generated
    w = Sourced Written

-- | Regroup the declarations given and compare the result.
regroups :: Toolchain -> String -> [Sourced String] -> [String] -> Test
regroups tc n input want = Test ("regroup: " ++ n) $ do
  r <- parseModuleFlags tc ["-haddock"] text
  pure $ case r of
    Nothing -> FailedWith "does not parse"
    Just m
      | ds <- filter (not . isSeparator) m.hsmodDecls,
        length ds == length input ->
          let got = map shown (regroupDecls (zipWith withDecl input ds))
           in if got == want
                then Passed
                else FailedWith ("got " ++ intercalate ", " got)
      | otherwise -> FailedWith "unexpected input"
  where
    -- Each element after a separator, so the parser joins nothing.
    text = unlines ("module Test where" : concat [[separator, i.item] | i <- input])
    separator = "sep_ = ()"
    withDecl i d = Sourced i.origin d

-- | Mark and regroup the bindings of a let, its lines given, and
-- compare the result. The separators are dropped first, so the
-- bindings around one sit next to each other with nothing between.
regroupsBinds :: Toolchain -> String -> [String] -> [String] -> Test
regroupsBinds tc n input want = Test ("regroup bindings: " ++ n) $ do
  r <- parseModuleFlags tc [] text
  pure $ case r >>= letGroup of
    Nothing -> FailedWith "does not parse"
    Just (bs, sigs) ->
      let kept = filter (not . isSeparator . valD) (bindsList bs)
          got = map (shown . valD) (regroupBinds (markApart kept (map getLocA sigs)))
       in if got == want
            then Passed
            else FailedWith ("got " ++ intercalate ", " got)
  where
    text =
      unlines
        ["module Test where", "x = let", unlines (map ("      " ++) input) ++ "  in ()"]
    valD (L l b) = L l (ValD noExtField b)
    letGroup m = case [g | Just g <- map letOf (matches m)] of
      g : _ -> Just g
      [] -> Nothing
    matches :: HsModule GhcPs -> [Match GhcPs (LHsExpr GhcPs)]
    matches m =
      [mt | L _ (ValD _ FunBind {fun_matches = MG _ (L _ [L _ mt])}) <- m.hsmodDecls]
    letOf :: Match GhcPs (LHsExpr GhcPs) -> Maybe (LHsBinds GhcPs, [LSig GhcPs])
    letOf mt = case [e | L _ (GRHS _ _ e) <- rhsList mt.m_grhss] of
      [L _ (HsLet _ (HsValBinds _ (ValBinds _ bs sigs)) _)] -> Just (bs, sigs)
      _ -> Nothing

isSeparator :: LHsDecl GhcPs -> Bool
isSeparator d = case unLoc d of
  ValD _ FunBind {fun_id = L _ n} -> occNameString (rdrNameOcc n) == "sep_"
  _ -> False

shown :: LHsDecl GhcPs -> String
shown d = case unLoc d of
  ValD _ FunBind {fun_id = L _ n, fun_matches = MG _ (L _ ms)} ->
    occNameString (rdrNameOcc n) ++ "/" ++ show (length ms)
  DocD {} -> "doc"
  _ -> "other"
