-- | Why @Spread@ can't stand in some patterns of a body. Pure.
--
-- See Note [Spread in patterns].
module Macrame.Internal.PatternSpread
  ( -- * Checking
    patternSpreads,
  )
where

import Data.Data (Data, cast, gmapQ)
import GHC.Hs
  ( ExprLStmt,
    GRHS (..),
    GRHSs (..),
    GhcPs,
    HsBindLR (..),
    HsDecl (..),
    HsUntypedSplice (..),
    LHsDecl,
    LHsExpr,
    LHsType,
    LMatch,
    LPat,
    Match (..),
    Pat (..),
    SpliceDecl (..),
    SpliceDecoration (..),
    StmtLR (..),
  )
import GHC.Parser.Annotation (getLocA)
import GHC.Types.Name.Occurrence (isSymOcc)
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import Macrame.Internal.Clause
  ( Comprehension (..),
    eachAlternative,
    eachEquation,
    eachPattern,
    exprEach,
    loopWordOf,
  )
import Macrame.Internal.Compat (ConArgs (..), conPatArgs, matchPats, rhsList)
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    LoopWord (..),
    MalformedSpread (..),
    PatternSpreadProblem (..),
    SpreadProblem (..),
  )
import Macrame.Internal.Hygiene (opaqueExpr)
import Macrame.Internal.Term (Syntax (..), noSyntaxInside)
import Macrame.Internal.Walk (lineUse, patSpread, stripPar)

{- Note [Spread in patterns]

Spread xs in a pattern can only be an argument of a constructor in
prefix form, in a pattern that binds local variables. The operand is a
bare word. Parentheses around the Spread or the word don't count. Any
other form gets one error, the first that applies:

1. InHiddenForm: anywhere inside arrow notation, a splice or a pattern
   synonym declaration. The hygiene walk doesn't look there. The
   arguments of an expand written there are refused too;
2. InGenerator: in the pattern of a loop's generator;
3. InDefinition: in a pattern binding at the top of a declaration body,
   or right inside a class or instance;
4. NotConstructorArgument;
5. OperandNotAName.

The form alone is not enough to tell: what is around it counts. The
sweep of the reader doesn't know what is around a site, and loops are
only opened later, by the checker. So this is a pass of its own, over
the raw body, from the top.

The sweep still refuses every Spread p, as Misplaced. The reader keeps
the errors of this pass, and the sweep's at any other place. So what
this pass lets through, or misses, is still an error.

Left to their own errors: what is inside a refused Spread or a
misplaced Each, and the lets of a loop. These take only name bindings,
so no pattern can stand there. For them the reader drops the sweep's
error too: only the checker reports the let.
-}

-- | What is around the code being walked.
data Around = Around {reach :: Reach, level :: Level}

-- | Whether the code is inside a form the hygiene walk skips.
data Reach = Seen | Hidden

-- | Where a pattern binding stands. At the top, or right inside a
-- class or instance, its names are definitions of the using module.
data Level = Top | Inner

-- | What a pattern binds.
data Role = LocalBinders | Definitions | LoopVariables

-- | What is right above a pattern, parentheses left out.
data Place = ConstructorArgument | OtherPlace

-- * Checking

-- | The errors of the @Spread@s in the patterns of a whole body. The
-- form that is allowed gives none.
patternSpreads :: Syntax -> [Diagnostic]
patternSpreads s = case s of
  ExprSyntax e -> code (seen Inner) e
  TySyntax t -> code (seen Inner) t
  DeclsSyntax ds -> code (seen Top) ds
  AltSyntax m -> code (seen Inner) m
  where
    seen level = Around {reach = Seen, level}

-- * Internal

-- | Walk some code. See Note [Spread in patterns].
code :: (Data a) => Around -> a -> [Diagnostic]
code cx x
  | Just p <- cast x = pattern_ cx LocalBinders OtherPlace p
  | Just b <- cast x = binding cx b
  | Just e <- cast x = expression cx e
  | Just (L _ m :: LMatch GhcPs (LHsExpr GhcPs)) <- cast x,
    Just p <- eachAlternative m =
      alternativeLoop cx m p
  | Just d <- cast x, Just e <- plainLine d = expression cx e
  | Just (q :: HsUntypedSplice GhcPs) <- cast x = parts (hidden cx) q
  | noSyntaxInside x = []
  | otherwise = parts cx x

parts :: (Data a) => Around -> a -> [Diagnostic]
parts cx = concat . gmapQ (code cx)

hidden, inner :: Around -> Around
hidden cx = cx {reach = Hidden}
inner cx = cx {level = Inner}

binding :: Around -> HsBindLR GhcPs GhcPs -> [Diagnostic]
binding cx b = case b of
  _ | Just ms <- eachEquation b -> concatMap (equationLoop (inner cx) . unLoc) ms
  FunBind {} -> parts (inner cx) b
  PatBind {pat_lhs = p, pat_rhs = rhs} ->
    pattern_ cx role OtherPlace p ++ code (inner cx) rhs
  PatSynBind {} -> parts (hidden cx) b
  _ -> parts cx b
  where
    role = case cx.level of
      Top -> Definitions
      Inner -> LocalBinders

expression :: Around -> LHsExpr GhcPs -> [Diagnostic]
expression cx le
  | Just c <- exprEach le =
      concatMap (qualifier (inner cx)) c.qualifiers ++ code (inner cx) c.element
  | opaqueExpr (unLoc le) = parts (hidden cx) le
  | otherwise = parts (inner cx) le

-- | The expression of a line of declarations that is a use or a loop.
-- GHC parses such a line as a splice, but it is not one.
plainLine :: LHsDecl GhcPs -> Maybe (LHsExpr GhcPs)
plainLine ld = case unLoc ld of
  SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ e)) BareSplice)
    | Just _ <- lineUse ld -> Just e
    | Just _ <- exprEach (stripPar e) -> Just e
  _ -> Nothing

-- | One equation of a binding of @each@. In prefix form the first
-- pattern is the function: if it is not a variable, the reader refuses
-- the equation, and its patterns are skipped. The infix form is refused
-- too, but the right operand is still looked at if the left one is a
-- variable.
equationLoop :: Around -> Match GhcPs (LHsExpr GhcPs) -> [Diagnostic]
equationLoop cx m = case matchPats m of
  L _ VarPat {} : ps ->
    concatMap (pattern_ cx LocalBinders OtherPlace) ps ++ loopRhs cx m
  _ -> loopRhs cx m

-- | An alternative with @Each@, given its pattern.
alternativeLoop ::
  Around -> Match GhcPs (LHsExpr GhcPs) -> LPat GhcPs -> [Diagnostic]
alternativeLoop cx m each =
  maybe [] (pattern_ cx LocalBinders OtherPlace) (eachPattern each) ++ loopRhs cx m

-- | The right sides of an equation or alternative loop: the guards are
-- its qualifiers.
loopRhs :: Around -> Match GhcPs (LHsExpr GhcPs) -> [Diagnostic]
loopRhs cx m =
  concat
    [ concatMap (qualifier cx) qs ++ code cx e
    | L _ (GRHS _ qs e) <- rhsList m.m_grhss
    ]
    ++ code cx m.m_grhss.grhssLocalBinds

-- | A qualifier of a loop. Only a generator can have patterns.
qualifier :: Around -> ExprLStmt GhcPs -> [Diagnostic]
qualifier cx q = case unLoc q of
  BindStmt _ p xs -> pattern_ cx LoopVariables OtherPlace p ++ code cx xs
  _ -> []

pattern_ :: Around -> Role -> Place -> LPat GhcPs -> [Diagnostic]
pattern_ cx role place lp = case unLoc lp of
  _
    | Just operand <- patSpread lp ->
        [ MalformedSpread MkMalformedSpread {at = getLocA lp, problem = SpreadInPattern p}
        | Just p <- [problemOf cx role place operand]
        ]
  ParPat _ p -> pattern_ cx role place p
  ConPat _ (L _ c) args -> case conPatArgs args of
    PrefixArgs (_ : _) | Just EachCon <- loopWordOf c -> []
    PrefixArgs _ -> patternParts cx role ConstructorArgument lp
    TypeArgs -> patternParts cx role ConstructorArgument lp
    InfixArgs _ _ -> patternParts cx role OtherPlace lp
    RecordArgs -> patternParts cx role OtherPlace lp
  _ -> patternParts cx role OtherPlace lp

-- | The patterns right inside a pattern. The code inside one, like the
-- function of a view pattern, is walked as any code.
patternParts :: (Data a) => Around -> Role -> Place -> a -> [Diagnostic]
patternParts cx role place = concat . gmapQ part
  where
    part :: (Data b) => b -> [Diagnostic]
    part x
      | Just p <- cast x = pattern_ cx role place p
      | Just (e :: LHsExpr GhcPs) <- cast x = code cx e
      | Just (t :: LHsType GhcPs) <- cast x = code cx t
      | Just (q :: HsUntypedSplice GhcPs) <- cast x = code cx q
      | noSyntaxInside x = []
      | otherwise = patternParts cx role place x

-- | What is wrong with @Spread@ applied to an operand, if anything. See
-- Note [Spread in patterns].
problemOf :: Around -> Role -> Place -> LPat GhcPs -> Maybe PatternSpreadProblem
problemOf cx role place operand = case (cx.reach, role, place) of
  (Hidden, _, _) -> Just InHiddenForm
  (Seen, LoopVariables, _) -> Just InGenerator
  (Seen, Definitions, _) -> Just InDefinition
  (Seen, LocalBinders, OtherPlace) -> Just NotConstructorArgument
  (Seen, LocalBinders, ConstructorArgument)
    | isBareWord operand -> Nothing
    | otherwise -> Just OperandNotAName

-- | An unqualified name that is not an operator, maybe in parentheses.
isBareWord :: LPat GhcPs -> Bool
isBareWord lp = case unLoc lp of
  ParPat _ p -> isBareWord p
  VarPat _ (L _ r) -> plain r
  ConPat _ (L _ r) args | PrefixArgs [] <- conPatArgs args -> plain r
  _ -> False
  where
    plain r = case r of
      Unqual o -> not (isSymOcc o)
      _ -> False
