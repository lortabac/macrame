-- | Checking terms against sorts: the bodies of macro clauses and the
-- uses of macros. Tags and macro names are looked up through functions
-- given by the caller, so checking is pure in any 'Monad'.
--
-- See Note [Checking sorts].
module Macrame.Internal.Check
  ( -- * Types
    Env (..),
    MacroLookup (..),
    UsePlace (..),

    -- * Checking
    checkTerm,
    checkBody,
    checkUse,
  )
where

import Data.Functor.Compose (Compose (..))
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Parser.Annotation (LocatedN, getLocA, noAnnSrcSpan)
import GHC.Types.Name.Occurrence (OccName, occNameFS)
import GHC.Types.Name.Reader (RdrName, rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, unLoc)
import GHC.Utils.Lexeme (isLexConId, isLexVarId)
import GHC.Utils.Outputable (SDoc, ppr)
import Macrame.Internal.Clause (keywordOf)
import Macrame.Internal.Diagnostic
  ( Alternatives (..),
    AmbiguousMacro (..),
    Argument (..),
    Diagnostic (..),
    Mismatch (..),
    PassedMacroHasSortVariables (..),
    Place (..),
    Shown (..),
    SortMismatch (..),
    SortProblem (..),
    TermKind (..),
    UnknownMacro (..),
    UnknownPlace (..),
    UnknownReason (..),
    WrongFieldCount (..),
    WrongNumberOfArguments (..),
  )
import Macrame.Internal.Pattern
  ( Lookups (..),
    Reading,
    andThen,
    badTag,
    lookupThen,
    reject,
  )
import Macrame.Internal.Reader (TagLookup (..), Variables, isBound, isTagName, toData)
import Macrame.Internal.Report (sortsOr, termFound)
import Macrame.Internal.Scope (Entity, toGlobal)
import Macrame.Internal.Signature (BlockReason (..), Blocker (..), Verdict (..))
import Macrame.Internal.Sort
  ( Leaf (..),
    MacroSort (..),
    Result (..),
    Sort (Leaf, Macro, Shape, Variable),
    Tag (..),
    hasVariables,
    macroHasVariables,
    pprResult,
    pprSort,
  )
import Macrame.Internal.Sort qualified as Sort
import Macrame.Internal.Term
  ( Bound (..),
    Code (..),
    Hole (..),
    Identifier (..),
    Literal (..),
    LiteralValue (..),
    Node (..),
    Piece (..),
    SiteKind (..),
    Sorted (..),
    Syntax (..),
    TagRef (..),
    Term (..),
    Use (..),
    WrittenAs (..),
    pprTerm,
  )

{- Note [Checking sorts]

A term is checked against a sort. A body is checked against the result
of its macro, an argument of a use against its parameter.

Structure: what each sort takes.

- a list sort: a list, or a ':' chain whose tail has the list sort;
- a tuple sort: a tuple of that size; () takes ();
- S1 ::: S2: an annotated term;
- a shape: one of its tags, applied to its fields;
- Var and Con: a name of that case;
- Str: a string;
- Macro (...): the name of a macro of that sort.

A head variable of the same sort, or a use whose result is that sort,
fits there too. Anything else is a mismatch. A sort with a variable
fits any sort, and a use of a macro whose sort has a variable fits
anywhere: variables are not solved.

Code: at Expr and Ty, a term is code. How it may look depends on how it
was written. In an expression, Expr takes any term (type (..) too) and
Ty only a name, a hole or type (..). In a type, Ty takes any term and
Expr only a name, a literal or a hole.

Holes: in code, a head variable or a use is a hole. What it may have
depends on where it stands:

- an expression: Expr, Var, Con or Str;
- a type: Ty, Var or Con;
- a binder or an operator: Var, or Con for an uppercase name;
- a pattern variable: Var or Str;
- a line of declarations: Decls, from a use.

A head variable or a use alone at Expr or Ty is an expression or a
type hole, by the sort. Other terms at an expression or type site (a
':@' chain) are code.

Uses: the name must be a macro, then the number of arguments must be
right (else nothing more is checked), then each argument is checked
against its parameter, and the result against where the use stands.
A use named macro or expand is reported by the walk. A use named by a
head variable, or by a macro with errors of its own, is taken as it
is, arguments included.

Metadata: the fields of each piece are checked against the tag's
fields. Metadata never changes the sort of a term.

A name that refers to a suspended macro blocks the check: nothing is
reported. Mismatches are reported where the term is, with the place it
inherits (an argument, a body). One binder can give two holes (a
function's name and its equation's): the same mismatch at the same
name is reported once.
-}

-- * Checking

-- | What a name turned out to be, where a macro is needed.
data MacroLookup
  = IsMacro MacroSort
  | MacroNotInScope
  | MacroAmbiguous Entity (NonEmpty Entity)
  | -- | A value that is not a macro.
    NotMacro
  | -- | A suspended macro.
    MacroHeld OccName
  | -- | A macro with errors of its own, reported elsewhere.
    MacroSkipped

-- | What checking needs from outside.
data Env m = Env
  { -- | Constructor and shape lookups. The tag lookup is not used
    -- here.
    lookups :: Lookups m,
    -- | Look a macro name up.
    macro :: LocatedN RdrName -> m MacroLookup,
    -- | The variables of the clause's head.
    variables :: Variables,
    -- | A term for a message: its source, or else its printed form.
    shown :: SrcSpan -> SDoc -> Shown
  }

-- | Where an outermost use stands.
data UsePlace = UseInExpression | UseInType | UseAsLine

-- | Check a term against a sort.
checkTerm ::
  (Monad m) => Env m -> WrittenAs -> Place -> Sort -> Term -> m (Verdict Term)
checkTerm env w p s t =
  once <$> getCompose (sorted env here s t)
  where
    here = Where {place = p, writtenAs = w, argument = Nothing}

-- | Check the body of a clause of a macro against its result.
checkBody ::
  (Monad m) => Env m -> WrittenAs -> RdrName -> Result -> Term -> m (Verdict Sorted)
checkBody env w name r t = once <$> getCompose (Sorted r <$> checked)
  where
    here = Where {place = InClauseBody name, writtenAs = w, argument = Nothing}
    checked = case r of
      Returns s -> sorted env here s t
      ReturnsDecls -> case t.node of
        Code c | DeclsSyntax _ <- c.syntax, null t.metadata -> holes env here c t
        _ -> mismatch env here.place (Shown (pprResult r)) (byWriting w) t

-- | Check an outermost use, and its result against where it stands.
checkUse :: (Monad m) => Env m -> UsePlace -> Term -> m (Verdict Sorted)
checkUse env p t = once <$> getCompose checked
  where
    (k, w, fallback) = case p of
      UseInExpression -> (ExprHole, AsExpression, Returns (Leaf ExprSort))
      UseInType -> (TypeHole, AsType, Returns (Leaf TySort))
      UseAsLine -> (LineHole, AsExpression, ReturnsDecls)
    here = Where {place = InTerm, writtenAs = w, argument = Nothing}
    checked = case t.node of
      Use u ->
        (\r -> Sorted (maybe fallback (.result) r.sort) r.term)
          <$> use env t u (holeResult env k t u)
      _ -> Sorted fallback <$> hole env here k t

-- * Internal

-- | Where a term is checked.
data Where = Where
  { place :: Place,
    writtenAs :: WrittenAs,
    -- | Set when the term is a whole argument of a use.
    argument :: Maybe Argument
  }

-- | The same place, for a part of the term.
part :: Where -> Where
part w = w {argument = Nothing}

-- | The kinds of hole. See Note [Checking sorts].
data HoleKind = ExprHole | TypeHole | VarHole | ConHole | PatternHole | LineHole

-- | The sorts a hole takes. A line takes only Decls.
holeSorts :: HoleKind -> [Sort]
holeSorts k = map Leaf $ case k of
  ExprHole -> [ExprSort, VarSort, ConSort, StrSort]
  TypeHole -> [TySort, VarSort, ConSort]
  VarHole -> [VarSort]
  ConHole -> [ConSort]
  PatternHole -> [VarSort, StrSort]
  LineHole -> []

-- | The expected line of a mismatch at a hole.
holeExpected :: HoleKind -> Shown
holeExpected k = case k of
  LineHole -> Shown (pprResult ReturnsDecls)
  _ -> sortsOr (holeSorts k)

-- | Whether a hole takes a use with this result.
holeTakes :: HoleKind -> Result -> Bool
holeTakes k r = case r of
  ReturnsDecls | LineHole <- k -> True
  ReturnsDecls -> False
  Returns s -> hasVariables s || s `elem` holeSorts k

-- | Two sorts that may be the same: equal, or one has a variable.
sameSort :: Sort -> Sort -> Bool
sameSort a b = hasVariables a || hasVariables b || a == b

-- | The kind of a term of the wrong sort, by how it was written.
byWriting :: WrittenAs -> TermKind
byWriting w = case w of
  AsExpression -> ExpressionTerm
  AsType -> TypeTerm

-- | A sort for a message.
sortShown :: Sort -> Shown
sortShown = Shown . pprSort

-- | What a use is, by its result.
useTerm :: Result -> TermKind
useTerm = UseTerm . Shown . pprResult

-- | Report each mismatch at a name once. See Note [Checking sorts].
once :: Verdict a -> Verdict a
once v = case v of
  Unreadable ds -> Unreadable (NonEmpty.nubBy sameName ds)
  _ -> v
  where
    sameName a b = case (a, b) of
      (SortMismatch x, SortMismatch y)
        | Mismatch m <- x.problem,
          Mismatch n <- y.problem,
          ForName p <- m.place,
          ForName q <- n.place ->
            m.at == n.at && p == q
      _ -> False

-- | A term of the wrong sort, reported where it is.
mismatch ::
  (Applicative m) => Env m -> Place -> Shown -> TermKind -> Term -> Reading m a
mismatch env p e k t = mismatchAt p e k t.at (env.shown t.at (pprTerm t))

-- | Something of the wrong sort, reported at a span, with its text.
mismatchAt ::
  (Applicative m) => Place -> Shown -> TermKind -> SrcSpan -> Shown -> Reading m a
mismatchAt p e k at written =
  reject . SortMismatch $
    MkSortMismatch
      { problem =
          Mismatch
            MkMismatch {at, place = p, expected = e, found = termFound k written}
      }

-- | A term against a sort: its metadata, then the term.
sorted :: (Monad m) => Env m -> Where -> Sort -> Term -> Reading m Term
sorted env w s t =
  (\ps r -> r {metadata = r.metadata ++ ps})
    <$> traverse (piece env (part w)) t.metadata
    <*> bare env w s t {metadata = []}

-- | A piece of metadata: its fields against the tag's.
piece :: (Monad m) => Env m -> Where -> Piece -> Reading m Piece
piece env w p =
  Compose (env.lookups.shape p.tag.written p.tag.shape) `andThen` \decl ->
    case find (\tg -> tg.name == p.tag.constructor) decl.tags of
      Just tg -> Piece p.tag <$> fields env w p.tag.written tg p.fields
      Nothing -> badTag p.tag.written (IsTag p.tag.constructor p.tag.shape)

-- | The fields of a tag against their sorts.
fields ::
  (Monad m) => Env m -> Where -> LocatedN RdrName -> Tag -> [Term] -> Reading m [Term]
fields env w n tg ts
  | length tg.fields == length ts = sequenceA (zipWith (sorted env w) tg.fields ts)
  | otherwise =
      reject . SortMismatch $
        MkSortMismatch
          { problem =
              WrongFieldCount
                MkWrongFieldCount
                  { at = getLocA n,
                    tag = unLoc n,
                    declared = length tg.fields,
                    given = length ts
                  }
          }

-- | A term with no metadata against a sort.
bare :: (Monad m) => Env m -> Where -> Sort -> Term -> Reading m Term
bare env w s t = case s of
  Leaf ExprSort -> codeAt env w ExprCode t
  Leaf TySort -> codeAt env w TyCode t
  _ -> case t.node of
    Bound b
      | sameSort b.sort s -> pure t
      | otherwise -> mismatch env w.place expected (VariableTerm (sortShown b.sort)) t
    Use u -> (.term) <$> use env t u (useResult env s t u)
    _ -> structure env w s t
  where
    expected = sortShown s

-- | The result of a use, at a sort.
useResult :: (Applicative m) => Env m -> Sort -> Term -> Use -> MacroSort -> Reading m ()
useResult env s t u m = case m.result of
  _ | macroHasVariables m -> pure ()
  Returns r | sameSort r s -> pure ()
  r -> mismatch env (InResult u.macro.name) (sortShown s) (useTerm r) t

-- | The result of a use, at a hole.
holeResult ::
  (Applicative m) => Env m -> HoleKind -> Term -> Use -> MacroSort -> Reading m ()
holeResult env k t u m
  | macroHasVariables m || holeTakes k m.result = pure ()
  | otherwise =
      mismatch
        env
        (InResult u.macro.name)
        (holeExpected k)
        (useTerm m.result)
        t

-- | A term at a sort that is not code, not a head variable and not a
-- use.
structure :: (Monad m) => Env m -> Where -> Sort -> Term -> Reading m Term
structure env w s t = case (s, t.node) of
  (Variable _, _) -> pure t
  (Sort.List e, List ts) -> node List <$> traverse (sorted env w' e) ts
  (Sort.List e, ConsChain xs tl) ->
    (\ys u -> t {node = ConsChain ys u})
      <$> traverse (sorted env w' e) xs
      <*> sorted env w' s tl
  (Sort.Tuple a b cs, Tuple x y zs)
    | length cs == length zs ->
        (\x' y' zs' -> t {node = Tuple x' y' zs'})
          <$> sorted env w' a x
          <*> sorted env w' b y
          <*> sequenceA (zipWith (sorted env w') cs zs)
  (Sort.Unit, Unit) -> pure t
  (Sort.Annotated s1 s2, Annotated e ty) ->
    (\e' ty' -> t {node = Annotated e' ty'})
      <$> sorted env w' s1 e
      <*> sorted env w' {writtenAs = AsType} s2 ty
  (Shape e, _) | Just g <- tagged t -> shapeTag env w' e t g.tag g.fields
  (Leaf VarSort, Ident i) -> case nameForm i.name of
    LowerName -> pure t
    UpperName -> wrong UppercaseName
    SymbolName -> wrong OperatorName
  (Leaf ConSort, Ident i) -> case nameForm i.name of
    UpperName -> pure t
    LowerName -> wrong LowercaseName
    SymbolName -> wrong OperatorName
  (Leaf StrSort, Lit l) | StringLit _ <- l.value -> pure t
  (Macro m, Ident i) -> macroName env w m t i
  _ -> wrong (byWriting w.writtenAs)
  where
    w' = part w
    node f xs = t {node = f xs}
    wrong k = mismatch env w.place (sortShown s) k t

-- | A tag and its fields, as written.
data Tagged = Tagged {tag :: Identifier, fields :: [Term]}

-- | A tag applied to its fields, as a term.
tagged :: Term -> Maybe Tagged
tagged t = case t.node of
  Ident i | isTagName i.name -> Just Tagged {tag = i, fields = []}
  App f (x :| xs)
    | null f.metadata,
      Ident i <- f.node,
      isTagName i.name ->
        Just Tagged {tag = i, fields = x : xs}
  _ -> Nothing

-- | A use, checked, and the sort of its macro. No sort for a use taken
-- as it is.
data Used = Used {term :: Term, sort :: Maybe MacroSort}

-- | A tag at a shape: one of the shape's tags, with its fields.
shapeTag ::
  (Monad m) => Env m -> Where -> Entity -> Term -> Identifier -> [Term] -> Reading m Term
shapeTag env w e t i fs =
  env.lookups.constructor n `lookupThen` \l -> case l of
    IsTag c ty
      | ty /= e -> wrong
      | otherwise ->
          Compose (env.lookups.shape n e) `andThen` \decl ->
            case find (\tg -> tg.name == c) decl.tags of
              Just tg ->
                (\fs' -> t {node = Node ref fs'}) <$> fields env w n tg fs
                where
                  ref = TagRef {written = n, constructor = c, shape = ty}
              Nothing -> wrong
    other -> badTag n other
  where
    n = toData (L (noAnnSrcSpan i.at) i.name)
    wrong = mismatch env w.place (sortShown (Shape e)) (byWriting w.writtenAs) t

-- | How a name is spelled.
data NameForm = LowerName | UpperName | SymbolName

nameForm :: RdrName -> NameForm
nameForm r
  | isLexConId fs = UpperName
  | isLexVarId fs = LowerName
  | otherwise = SymbolName
  where
    fs = occNameFS (rdrNameOcc r)

-- | A name at @Macro sig@: a macro of that sort.
macroName ::
  (Monad m) => Env m -> Where -> MacroSort -> Term -> Identifier -> Reading m Term
macroName env w sig t i =
  named env place i.at i.name `andThen` \found -> case found of
    Nothing -> pure t
    Just m
      | macroHasVariables m ->
          reject . SortMismatch $
            MkSortMismatch
              { problem =
                  PassedMacroHasSortVariables
                    MkPassedMacroHasSortVariables {at = i.at, name = i.name}
              }
      | macroHasVariables sig || m == sig -> pure t
      | otherwise ->
          mismatch
            env
            (PassedByName i.name)
            (sortShown (Macro sig))
            (MacroTerm (sortShown (Macro m)))
            t
  where
    place = maybe (AtSort (sortShown (Macro sig))) AtParameter w.argument

-- | Look a macro name up. Nothing: a macro taken as it is.
named ::
  (Functor m) =>
  Env m ->
  UnknownPlace ->
  SrcSpan ->
  RdrName ->
  Reading m (Maybe MacroSort)
named env place at r = Compose (judge <$> env.macro (L (noAnnSrcSpan at) r))
  where
    unknown reason = Unreadable (UnknownMacro MkUnknownMacro {at, name = r, reason} :| [])
    judge l = case l of
      IsMacro m -> Readable (Just m)
      MacroSkipped -> Readable Nothing
      MacroNotInScope -> unknown (NotInScope place)
      NotMacro -> unknown NotAMacro
      MacroAmbiguous e es ->
        Unreadable
          ( AmbiguousMacro
              MkAmbiguousMacro
                { at,
                  name = r,
                  candidates = Alternatives (toGlobal e) (fmap toGlobal es)
                }
              :| []
          )
      MacroHeld o -> Blocked (Blocker (Just at) (InvolvesSuspended o) :| [])

-- | A use: its name, its arguments, then its result with the check
-- given. Also the macro's sort, unless the use is taken as it is.
use ::
  (Monad m) =>
  Env m ->
  Term ->
  Use ->
  (MacroSort -> Reading m ()) ->
  Reading m Used
use env t u result
  | Just _ <- keywordOf name = taken
  | isBound env.variables name = taken
  | otherwise =
      named env AfterExpand u.macro.at name `andThen` \found -> case found of
        Nothing -> taken
        Just m
          | length m.parameters /= length u.arguments ->
              reject . WrongNumberOfArguments $
                MkWrongNumberOfArguments
                  { at = t.at,
                    macro = name,
                    arity = length m.parameters,
                    given = length u.arguments
                  }
          | otherwise ->
              (\as () -> Used {term = t {node = Use u {arguments = as}}, sort = Just m})
                <$> sequenceA (zipWith3 checkArg [1 ..] m.parameters u.arguments)
                <*> result m
  where
    name = u.macro.name
    taken = pure Used {term = t, sort = Nothing}
    checkArg n s a =
      let arg = Argument {macro = name, position = n}
          at = Where {place = InArgument arg, writtenAs = u.written, argument = Just arg}
       in sorted env at s a

-- | Which code: expression or type.
data CodeSort = ExprCode | TyCode

-- | A term with no metadata at @Expr@ or @Ty@. See Note [Checking sorts].
codeAt :: (Monad m) => Env m -> Where -> CodeSort -> Term -> Reading m Term
codeAt env w c t = case (c, w.writtenAs) of
  (ExprCode, AsExpression) -> case t.node of
    Code k | ExprSyntax _ <- k.syntax -> holes env w k t
    Code k | TySyntax _ <- k.syntax -> wrong TypeTerm
    TypeForm x ->
      (\x' -> t {node = TypeForm x'}) <$> sorted env w' {writtenAs = AsType} ty x
    _ -> neutral ExprHole ExpressionTerm
  (ExprCode, AsType) -> case t.node of
    Ident _ -> pure t
    Lit _ -> pure t
    Bound _ -> hole env w ExprHole t
    Use _ -> hole env w ExprHole t
    _ -> wrong TypeTerm
  (TyCode, AsType) -> case t.node of
    Code k | TySyntax _ <- k.syntax -> holes env w k t
    _ -> neutral TypeHole TypeTerm
  (TyCode, AsExpression) -> case t.node of
    Ident _ -> pure t
    Bound _ -> hole env w TypeHole t
    Use _ -> hole env w TypeHole t
    -- The keyword is dropped: the term is a type.
    TypeForm x -> sorted env w' {writtenAs = AsType} ty x
    _ -> wrong ExpressionTerm
  where
    w' = part w
    sortOf = case c of
      ExprCode -> Leaf ExprSort
      TyCode -> Leaf TySort
    ty = Leaf TySort
    again = sorted env w' sortOf
    wrong k = mismatch env w.place (sortShown sortOf) k t
    -- The forms that are code as they are, their parts code too.
    neutral h k = case t.node of
      Ident _ -> pure t
      Lit _ -> pure t
      Unit -> pure t
      List xs -> (\ys -> t {node = List ys}) <$> traverse again xs
      Tuple a b cs ->
        (\a' b' cs' -> t {node = Tuple a' b' cs'})
          <$> again a
          <*> again b
          <*> traverse again cs
      App f xs -> (\f' ys -> t {node = App f' ys}) <$> again f <*> traverse again xs
      ConsChain xs tl ->
        (\ys u -> t {node = ConsChain ys u}) <$> traverse again xs <*> hole env w' h tl
      Annotated e k' ->
        (\e' k'' -> t {node = Annotated e' k''})
          <$> again e
          <*> sorted env w' {writtenAs = AsType} ty k'
      Bound _ -> hole env w h t
      Use _ -> hole env w h t
      _ -> wrong k

-- | The holes of code, by site.
holes :: (Monad m) => Env m -> Where -> Code -> Term -> Reading m Term
holes env w c t = (\hs -> t {node = Code c {holes = hs}}) <$> traverse one c.holes
  where
    one h = Hole h.site <$> hole env w (kindOf h) h.term
    kindOf h = case h.site of
      ExprSite -> ExprHole
      TypeSite -> TypeHole
      NameSite -> byCase h.term
      OperatorSite -> byCase h.term
      PatternSite -> PatternHole
      LineSite -> LineHole
    byCase x = case x.node of
      Bound b | UpperName <- nameForm (unLoc b.name) -> ConHole
      _ -> VarHole

-- | A term at a hole. See Note [Checking sorts].
hole :: (Monad m) => Env m -> Where -> HoleKind -> Term -> Reading m Term
hole env w k t =
  (\ps r -> r {metadata = r.metadata ++ ps})
    <$> traverse (piece env (part w)) t.metadata
    <*> inner t {metadata = []}
  where
    inner x = case x.node of
      Bound b
        | hasVariables b.sort || b.sort `elem` holeSorts k -> pure x
        | otherwise ->
            -- Shown by its name: the source of an operator site has
            -- backticks.
            mismatchAt
              (ForName (unLoc b.name))
              (holeExpected k)
              (VariableTerm (sortShown b.sort))
              (getLocA b.name)
              (Shown (ppr (unLoc b.name)))
      Use u -> (.term) <$> use env x u (holeResult env k x u)
      _ -> case k of
        TypeHole -> codeAt env w {writtenAs = AsType} TyCode x
        _ -> codeAt env w {writtenAs = AsExpression} ExprCode x
