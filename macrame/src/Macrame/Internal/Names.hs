-- | Name bindings: the @where@ part of a clause, read at the definition
-- and built at each expansion. Pure.
--
-- See Note [Name bindings].
module Macrame.Internal.Names
  ( -- * Name bindings
    NameBindings,
    nameBindings,
    noNameBindings,
    NameBinding (..),
    PlaceholderKind (..),
    PlaceholderUse (..),
    NameExpr (..),
    NameForm (..),

    -- * Reading
    Checked,
    Scope (..),
    ScopeVariable (..),
    Placeholder (..),
    emptyScope,
    headScope,
    scopeVariables,
    ClauseNames (..),
    readClauseNames,
    readLetBindings,
    readNameExpr,
    namesUsed,

    -- * Building
    NameFailure (..),
    buildNames,

    -- * Unused parameters
    unusedParameters,

    -- * Internal

    -- | Exported for the unit tests.
    nameProblem,
    capitalize,
    uncapitalize,
  )
where

import Data.Char (isAlphaNum, isUpper, toLower, toUpper)
import Data.Foldable (toList)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (sortBy, stripPrefix)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Data.FastString (LexicalFastString (..), fsLit, unpackFS)
import GHC.Hs
  ( GRHS (..),
    GRHSs (..),
    GhcPs,
    HsBindLR (..),
    HsExpr (..),
    HsIPBinds (..),
    HsLocalBinds,
    HsLocalBindsLR (..),
    HsMatchContext (..),
    HsValBindsLR (..),
    LHsBind,
    LHsExpr,
    LSig,
    Match (..),
    MatchGroup (..),
    Pat (..),
    eqEmptyLocalBinds,
  )
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Types.Name.Occurrence
  ( dataName,
    isDataOcc,
    isSymOcc,
    isVarOcc,
    mkOccNameFS,
    occNameFS,
    occNameString,
    varName,
  )
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, leftmost_smallest, unLoc)
import GHC.Unit.Module (Module)
import GHC.Utils.Lexeme (startsVarId)
import GHC.Utils.Outputable (SDoc, ppr, text, (<+>))
import GHC.Utils.Panic (pprPanic)
import Language.Haskell.Syntax.Basic (SrcStrictness (..))
import Macrame.Internal.Clause
  ( Body,
    Equation (..),
    bodySpellingsOutsideLoopLets,
    loopWordOf,
    spellingsIn,
  )
import Macrame.Internal.Compat
  ( ConArgs (..),
    conPatArgs,
    matchPats,
    rhsList,
    stringLiteral,
  )
import Macrame.Internal.Diagnostic
  ( ArgumentNotAName (..),
    Binders (..),
    BindingProblem (..),
    BoundTwice (..),
    Cycle (..),
    Diagnostic (..),
    Expansion,
    LoopWordUse (..),
    MalformedMacroName (..),
    MalformedNameBinding (..),
    Mismatch (..),
    NameCase (..),
    NamePrefixMismatch (..),
    NameProblem (..),
    ParameterKind (..),
    Place (..),
    ReservedName (..),
    ReservedUse (..),
    ShowNotAtTop (..),
    Shown (..),
    SortMismatch (..),
    SortProblem (..),
    TermKind (..),
    UnusedMacroParameter (..),
    UppercaseString (..),
    location,
  )
import Macrame.Internal.Match (Bindings)
import Macrame.Internal.NameBinding
  ( NameBinding (..),
    NameBindings (..),
    NameExpr (..),
    NameForm (..),
    PlaceholderKind (..),
    PlaceholderUse (..),
    nameBindings,
    noNameBindings,
  )
import Macrame.Internal.Pattern (Variable (..))
import Macrame.Internal.Reader (Variables)
import Macrame.Internal.Report (sortsOr, termFound)
import Macrame.Internal.Sort (Leaf (..), Sort (..), pprSort)
import Macrame.Internal.Term
  ( IdentSource (..),
    Identifier (..),
    Literal (..),
    LiteralValue (..),
    Meaning (..),
    Node (..),
    Term (..),
    pprTerm,
  )

{- Note [Name bindings]

The where part of a clause holds name bindings, each of the form
'Placeholder = name expression'. An item is a binding when it is:

- 'p = e', with p an unqualified lowercase name that is not an
  operator, or 'P = e', with P an unqualified constructor name and no
  arguments;
- with one unguarded right side, no where part of its own, and no
  strictness mark.

Anything else (a signature, arguments, a guard, '!x = ..', '(+++) = ..')
is MalformedNameBinding, at the whole item.

'p = show e', at the top, makes a string placeholder, of sort Str; it
must be lowercase. Any other binding makes a name placeholder, of sort
Var or Con by the case of its spelling. The grammar of e:

- "text";
- a head variable of sort Var, Con or Str (else SortMismatch);
- another placeholder of the same where part;
- e1 ++ e2, capitalize e, uncapitalize e, dropPrefix p e, (e).

The operation words count only in function position. 'show' below the
top has its own message. A loop word (each, spread, Each, Spread) as an
operand is ReservedName. Anything else is MalformedNameBinding at the
part that is wrong.

A placeholder can't be named by a loop word either (ReservedName).

A placeholder can't take the name of a head variable or of another
placeholder. Every form error and clash is reported. Only when there
is none are cycles looked for: each cycle once, at its first binding,
with its names in source order. With no cycle, the bindings are kept
in source order, each moved after the ones it uses.

At each expansion, after the clause is picked, the bindings are
evaluated in that order. A head variable gives the text of the name or
the string it is bound to; its metadata is dropped. A qualified name
is ArgumentNotAName, and dropPrefix with a prefix that is not there is
NamePrefixMismatch. A name placeholder that the body uses must give a
valid name of its case that is not reserved (MalformedMacroName). A
valid name is a letter or '_', then letters, digits, '_' and '''. The
reserved words are Haskell's, plus forall, _, macro and expand. One
used only in other bindings can give any text.

A name placeholder becomes an unqualified identifier, at the outermost
use and written in the module being compiled, so it is resolved there.
A string placeholder becomes a string literal.

A let qualifier of a loop holds name bindings too, read the same way,
with what the loop has in scope: head variables, loop variables, and
the placeholders of the where part and of earlier lets. Those are built
already when the let is: they are not part of its order. A placeholder
used only in lets of loops, or only by other bindings, can give any
text.
-}

-- * Name bindings

-- | What is in scope in a clause, by spelling: head variables, loop
-- variables and placeholders.
data Scope = Scope
  { variables :: Map LexicalFastString ScopeVariable,
    placeholders :: Map LexicalFastString Placeholder
  }

-- | A head variable or a loop variable.
data ScopeVariable = MkScopeVariable {kind :: ParameterKind, variable :: Variable}

-- | A placeholder, of the @where@ part or of a loop's @let@, with its
-- sort: @Var@, @Con@ or @Str@.
data Placeholder = MkPlaceholder {name :: LocatedN RdrName, sort :: Sort}

-- | Nothing in scope.
emptyScope :: Scope
emptyScope = Scope {variables = Map.empty, placeholders = Map.empty}

-- | The head variables of a clause, alone in scope.
headScope :: Map LexicalFastString Variable -> Scope
headScope vars =
  Scope
    { variables = fmap (\v -> MkScopeVariable {kind = HeadVariable, variable = v}) vars,
      placeholders = Map.empty
    }

-- | The sort of everything in scope, for the readers.
scopeVariables :: Scope -> Variables
scopeVariables s =
  Map.union (fmap (\v -> v.variable.sort) s.variables) (fmap (.sort) s.placeholders)

-- | Name bindings, and the scope with their placeholders added.
data ClauseNames = ClauseNames {bindings :: NameBindings, scope :: Scope}

-- * Reading

-- | Errors, or a value.
type Checked a = Either (NonEmpty Diagnostic) a

-- | Both values, or the errors of both.
both :: Checked a -> Checked b -> Checked (a, b)
both a b = case (a, b) of
  (Right x, Right y) -> Right (x, y)
  (Left e, Right _) -> Left e
  (Right _, Left e) -> Left e
  (Left e, Left f) -> Left (e <> f)

-- | Every value, or every error.
allOf :: [Checked a] -> Checked [a]
allOf = foldr (\x acc -> uncurry (:) <$> both x acc) (Right [])

-- | An item of the @where@ part that has the form of a binding.
data Item = Item
  { placeholder :: LocatedN RdrName,
    kind :: PlaceholderKind,
    -- | The right side, @show@ taken off for a string placeholder.
    rhs :: LHsExpr GhcPs,
    at :: SrcSpan,
    written :: SDoc
  }

-- | Read the @where@ part of a clause, with the clause's head
-- variables. See Note [Name bindings].
readClauseNames :: Map LexicalFastString Variable -> Equation -> Checked ClauseNames
readClauseNames vars eq =
  readLetBindings (headScope vars) (bodySpellingsOutsideLoopLets eq.body) eq.binds

-- | Read name bindings, in a scope: those of a @where@ part, or of a
-- loop's @let@. The set has what the code spells, the @let@s of loops
-- left out: a placeholder spelled only there is used only by other
-- bindings. See Note [Name bindings].
readLetBindings ::
  Scope -> Set LexicalFastString -> HsLocalBinds GhcPs -> Checked ClauseNames
readLetBindings outer used binds = either (Left . bySpan) Right $ do
  let written = whereItems binds
      shaped = map item written
      -- The items with the form of a binding: the others are errors, but
      -- these are still read, so every error shows.
      items = [i | Right i <- shaped]
      -- A malformed binding's name is in scope too: no second error where
      -- another binding uses it. It reads as a name until its sort is
      -- known.
      named =
        Map.fromList
          [ (spellingOf n, MkPlaceholder {name = n, sort = Leaf VarSort})
          | Right b <- written,
            Just n <- [bound b]
          ]
      scope = outer {placeholders = Map.union outer.placeholders named}
      others =
        [d | Left ds <- shaped, d <- toList ds]
          ++ loopPlaceholders items
          ++ uppercaseStrings items
          ++ clashes outer items
  (bs, ()) <-
    both
      (allOf [binding scope used i | i <- items])
      (maybe (Right ()) Left (nonEmpty others))
  ordered <- inOrder bs
  pure
    ClauseNames
      { bindings = NameBindings ordered,
        scope =
          outer
            { placeholders =
                Map.union
                  outer.placeholders
                  ( Map.fromList
                      [ ( spellingOf b.placeholder,
                          MkPlaceholder {name = b.placeholder, sort = sortOf b.kind}
                        )
                      | b <- bs
                      ]
                  )
            }
      }

-- | The items of a @where@ part, in source order.
whereItems :: HsLocalBinds GhcPs -> [Either SrcSpan (LHsBind GhcPs)]
whereItems lbs = map snd (sortBy (\a b -> leftmost_smallest (fst a) (fst b)) located)
  where
    located = case lbs of
      HsValBinds _ (ValBinds _ bs sigs) ->
        [(getLocA b, Right b) | b <- toList bs] ++ map signature sigs
      HsValBinds _ (XValBindsLR _) -> []
      HsIPBinds _ (IPBinds _ ips) -> [(getLocA i, Left (getLocA i)) | i <- ips]
      EmptyLocalBinds _ -> []
    signature :: LSig GhcPs -> (SrcSpan, Either SrcSpan (LHsBind GhcPs))
    signature s = (getLocA s, Left (getLocA s))

-- | The name an item binds, if it looks like a binding at all.
bound :: LHsBind GhcPs -> Maybe (LocatedN RdrName)
bound (L _ b) = case b of
  FunBind {fun_id = n@(L _ (Unqual _))} -> Just n
  PatBind {pat_lhs = L _ (ConPat _ n@(L _ (Unqual _)) _)} -> Just n
  _ -> Nothing

-- | An item with the form of a binding, or MalformedNameBinding at it.
item :: Either SrcSpan (LHsBind GhcPs) -> Checked Item
item i = case i of
  Left at -> notABinding at
  Right lb@(L _ b) -> case b of
    FunBind {fun_id = n@(L _ (Unqual o)), fun_matches = MG {mg_alts = L _ [L _ m]}}
      | isVarOcc o,
        not (isSymOcc o),
        null (matchPats m),
        FunRhs {mc_strictness = NoSrcStrict} <- m.m_ctxt,
        Just e <- simpleRhs m.m_grhss ->
          withKind n e
    PatBind {pat_lhs = L _ (ConPat _ n@(L _ (Unqual o)) args), pat_rhs = g}
      | isDataOcc o,
        not (isSymOcc o),
        PrefixArgs [] <- conPatArgs args,
        Just e <- simpleRhs g ->
          withKind n e
    _ -> notABinding (getLocA lb)
    where
      withKind n e = case showArgument e of
        Just x -> Right (made n StringPlaceholder x)
        Nothing ->
          Right (made n (NamePlaceholder (caseOf n)) e)
      caseOf n = if isUpperName n then Uppercase else Lowercase
      made n k e =
        Item {placeholder = n, kind = k, rhs = e, at = getLocA lb, written = ppr lb}

-- | Errors in source order.
bySpan :: NonEmpty Diagnostic -> NonEmpty Diagnostic
bySpan = NonEmpty.sortBy (\a b -> leftmost_smallest (location a) (location b))

-- | Placeholders named by a loop word.
loopPlaceholders :: [Item] -> [Diagnostic]
loopPlaceholders items =
  [ ReservedName MkReservedName {at = getLocA n, use = LoopWordMisused w LoopBound}
  | i <- items,
    let n = i.placeholder,
    Just w <- [loopWordOf (unLoc n)]
  ]

-- | String placeholders with an uppercase name.
uppercaseStrings :: [Item] -> [Diagnostic]
uppercaseStrings items =
  [ malformedAt
      (UppercaseString MkUppercaseString {at = getLocA n, name = unLoc n})
  | i <- items,
    StringPlaceholder <- [i.kind],
    let n = i.placeholder,
    isUpperName n
  ]

-- | The one unguarded right side, with no @where@ part.
simpleRhs :: GRHSs GhcPs (LHsExpr GhcPs) -> Maybe (LHsExpr GhcPs)
simpleRhs g = case rhsList g of
  [L _ (GRHS _ [] e)] | eqEmptyLocalBinds g.grhssLocalBinds -> Just e
  _ -> Nothing

-- | @show e@, maybe in parentheses: @e@.
showArgument :: LHsExpr GhcPs -> Maybe (LHsExpr GhcPs)
showArgument le = case unLoc le of
  HsPar _ inner -> showArgument inner
  HsApp _ (L _ (HsVar _ (L _ f))) x | isWord "show" f -> Just x
  _ -> Nothing

-- | A binding: its value read.
binding :: Scope -> Set LexicalFastString -> Item -> Checked NameBinding
binding scope used i = do
  v <- readNameExpr scope i.rhs
  pure
    NameBinding
      { placeholder = i.placeholder,
        kind = i.kind,
        value = v,
        use =
          if Set.member (spellingOf i.placeholder) used
            then UsedInBody
            else OnlyInBindings,
        at = i.at,
        written = i.written
      }

-- | Read a name expression. See Note [Name bindings].
readNameExpr :: Scope -> LHsExpr GhcPs -> Checked NameExpr
readNameExpr scope le = case unLoc le of
  HsPar _ inner -> readNameExpr scope inner
  HsLit _ l | Just (_, s) <- stringLiteral l -> made (Text s)
  HsVar _ n@(L _ r@(Unqual o))
    | Just w <- loopWordOf r ->
        Left (pure (ReservedName MkReservedName {at, use = LoopWordMisused w LoopAsName}))
    | Just v <- Map.lookup s scope.variables ->
        if v.variable.sort `elem` map Leaf [VarSort, ConSort, StrSort]
          then made (FromVariable n)
          else Left (pure (operandSort n v.variable.sort))
    | Map.member s scope.placeholders -> made (FromPlaceholder n)
    where
      s = LexicalFastString (occNameFS o)
  OpApp _ a (L _ (HsVar _ (L _ op))) b
    | isWord "++" op ->
        (\(x, y) -> NameExpr {at, form = Append x y, written = le})
          <$> both (readNameExpr scope a) (readNameExpr scope b)
  HsApp {} -> case spine le [] of
    (L _ (HsVar _ (L _ f)), args)
      | isWord "capitalize" f, [x] <- args -> one Capitalize x
      | isWord "uncapitalize" f, [x] <- args -> one Uncapitalize x
      | isWord "dropPrefix" f,
        [p, x] <- args ->
          (\(y, z) -> NameExpr {at, form = DropPrefix y z, written = le})
            <$> both (readNameExpr scope p) (readNameExpr scope x)
      | isWord "show" f, [_] <- args -> malformed (ShowNotAtTop MkShowNotAtTop {at})
    _ -> notABinding at
  _ -> notABinding at
  where
    at = getLocA le
    made f = Right NameExpr {at, form = f, written = le}
    one k x = (\y -> NameExpr {at, form = k y, written = le}) <$> readNameExpr scope x
    spine e args = case unLoc e of
      HsApp _ f x -> spine f (x : args)
      _ -> (e, args)

-- | A head variable of the wrong sort in a name expression.
operandSort :: LocatedN RdrName -> Sort -> Diagnostic
operandSort n s =
  SortMismatch
    MkSortMismatch
      { problem =
          Mismatch
            MkMismatch
              { at = getLocA n,
                place = InNameExpressionOperand,
                expected = sortsOr (map Leaf [VarSort, ConSort, StrSort]),
                found =
                  termFound (VariableTerm (Shown (pprSort s))) (Shown (ppr (unLoc n)))
              }
      }

-- | Placeholders that take the name of something in scope or of an
-- earlier placeholder.
clashes :: Scope -> [Item] -> [Diagnostic]
clashes scope items = go Map.empty items
  where
    go seen is = case is of
      [] -> []
      i : rest
        | Just v <- Map.lookup s scope.variables ->
            twice v.variable.name v.kind : go seen rest
        | Just p <- Map.lookup s scope.placeholders ->
            twice p.name Placeholder : go seen rest
        | Just first <- Map.lookup s seen -> twice first Placeholder : go seen rest
        | otherwise -> go (Map.insert s i.placeholder seen) rest
        where
          s = spellingOf i.placeholder
          twice first k =
            malformedAt
              ( BoundTwice
                  MkBoundTwice
                    { name = unLoc i.placeholder,
                      first = getLocA first,
                      second = getLocA i.placeholder,
                      binders = MkBinders {first = k, second = Placeholder}
                    }
              )

-- | The bindings, each after the ones it uses, or the cycles.
inOrder :: [NameBinding] -> Checked [NameBinding]
inOrder bs = case nonEmpty [cyclic c | CyclicSCC c <- sccs] of
  Just ds -> Left ds
  Nothing -> Right (stable Set.empty bs)
  where
    -- Source order, each binding after the ones it uses. A placeholder
    -- of another group (the where part, an earlier let) is built
    -- already.
    stable done todo = case break (ready done) todo of
      (_, []) -> []
      (before, b : after) ->
        b : stable (Set.insert (spellingOf b.placeholder) done) (before ++ after)
    own = Set.fromList [spellingOf b.placeholder | b <- bs]
    ready done b =
      all (\p -> Set.member p done || not (Set.member p own)) (placeholdersIn b.value)
    sccs =
      stronglyConnComp
        [(b, spellingOf b.placeholder, placeholdersIn b.value) | b <- bs]
    -- In source order.
    cyclic c = case sortBy (\x y -> leftmost_smallest x.at y.at) c of
      b : rest ->
        malformedAt
          ( Cycle
              MkCycle
                { at = b.at,
                  names = unLoc b.placeholder :| map (unLoc . (.placeholder)) rest
                }
          )
      [] -> pprPanic "Macrame.Internal.Names.inOrder" (text "an empty cycle")

-- | The placeholders a name expression uses.
placeholdersIn :: NameExpr -> [LexicalFastString]
placeholdersIn e = [spellingOf n | FromPlaceholder n <- formsIn e]

-- | The head variables and placeholders a name expression uses.
namesUsed :: NameExpr -> [LexicalFastString]
namesUsed e = concatMap named (formsIn e)
  where
    named f = case f of
      FromVariable n -> [spellingOf n]
      FromPlaceholder n -> [spellingOf n]
      _ -> []

-- | The forms of a name expression and of its parts.
formsIn :: NameExpr -> [NameForm]
formsIn e =
  e.form : case e.form of
    Append a b -> formsIn a ++ formsIn b
    Capitalize x -> formsIn x
    Uncapitalize x -> formsIn x
    DropPrefix p x -> formsIn p ++ formsIn x
    _ -> []

-- * Building

-- | A name binding that fails at an expansion: the part to quote, and
-- the error.
data NameFailure = NameFailure
  { at :: SrcSpan,
    written :: SDoc,
    report :: Expansion -> Diagnostic
  }

-- | Evaluate the bindings of a clause, with what its head bound, and
-- add the placeholders' terms. The module is the one being compiled,
-- the span the outermost use. See Note [Name bindings].
buildNames :: Module -> SrcSpan -> Bindings -> NameBindings -> Either NameFailure Bindings
buildNames here use b (NameBindings bs) = go Map.empty b bs
  where
    go texts acc todo = case todo of
      [] -> Right acc
      nb : rest -> do
        v <- evaluate b texts nb.value
        checked nb v
        let s = spellingOf nb.placeholder
        go (Map.insert s v texts) (Map.insert s (termOf nb v) acc) rest
    checked nb v = case (nb.kind, nb.use) of
      (NamePlaceholder c, UsedInBody)
        | Just p <- nameProblem c v ->
            Left
              NameFailure
                { at = nb.at,
                  written = nb.written,
                  report = \x ->
                    MalformedMacroName
                      MkMalformedMacroName
                        { expansion = x,
                          placeholder = unLoc nb.placeholder,
                          value = v,
                          problem = p
                        }
                }
      _ -> Right ()
    termOf nb v = case nb.kind of
      NamePlaceholder c ->
        Term
          { at = use,
            metadata = [],
            node =
              Ident
                Identifier
                  { name = Unqual (mkOccNameFS (space c) (fsLit v)),
                    at = use,
                    writtenIn = here,
                    referent = Nothing,
                    from = FromBuilt,
                    meaning = NotLookedUp
                  }
          }
      StringPlaceholder ->
        Term
          { at = use,
            metadata = [],
            node = Lit Literal {written = fsLit (show v), value = StringLit (fsLit v)}
          }
    space c = case c of
      Lowercase -> varName
      Uppercase -> dataName

-- | The text of a name expression.
evaluate ::
  Bindings -> Map LexicalFastString String -> NameExpr -> Either NameFailure String
evaluate b texts e = case e.form of
  Text s -> Right (unpackFS s)
  FromVariable n -> case Map.lookup (spellingOf n) b of
    Just t -> case t.node of
      Ident i -> case i.name of
        Qual {} ->
          Left
            NameFailure
              { at = getLocA n,
                written = ppr (unLoc n),
                report = \x ->
                  ArgumentNotAName MkArgumentNotAName {expansion = x, name = i.name}
              }
        -- Unqualified, or built in like (,): its text.
        _ -> Right (occNameString (rdrNameOcc i.name))
      Lit l | StringLit s <- l.value -> Right (unpackFS s)
      _ -> panic (pprTerm t)
    Nothing -> panic (text "unbound:" <+> ppr (unLoc n))
  FromPlaceholder n -> case Map.lookup (spellingOf n) texts of
    Just v -> Right v
    -- A placeholder built before these bindings: of the where part, or
    -- of an earlier let of a loop. Its term is in the bindings.
    Nothing -> case (.node) <$> Map.lookup (spellingOf n) b of
      Just (Ident i) -> Right (occNameString (rdrNameOcc i.name))
      Just (Lit l) | StringLit s <- l.value -> Right (unpackFS s)
      _ -> panic (text "not built:" <+> ppr (unLoc n))
  Append x y -> (++) <$> evaluate b texts x <*> evaluate b texts y
  Capitalize x -> capitalize <$> evaluate b texts x
  Uncapitalize x -> uncapitalize <$> evaluate b texts x
  DropPrefix p x -> do
    pv <- evaluate b texts p
    xv <- evaluate b texts x
    case stripPrefix pv xv of
      Just rest -> Right rest
      Nothing ->
        Left
          NameFailure
            { at = e.at,
              written = ppr e.written,
              report = \r ->
                NamePrefixMismatch
                  MkNamePrefixMismatch {expansion = r, name = xv, prefix = pv}
            }
  where
    panic = pprPanic "Macrame.Internal.Names.evaluate"

-- | The first character in uppercase. Empty text stays empty.
capitalize :: String -> String
capitalize s = case s of
  c : cs -> toUpper c : cs
  [] -> []

-- | The first character in lowercase. Empty text stays empty.
uncapitalize :: String -> String
uncapitalize s = case s of
  c : cs -> toLower c : cs
  [] -> []

-- | Why a text is not a good name of a case, if it isn't. See
-- Note [Name bindings].
nameProblem :: NameCase -> String -> Maybe NameProblem
nameProblem c s = case s of
  first : rest
    | all inName rest,
      Just c' <- caseOf first -> case (c, c') of
        (Lowercase, Uppercase) -> Just (WrongCase Lowercase)
        (Uppercase, Lowercase) -> Just (WrongCase Uppercase)
        (Lowercase, Lowercase) | s `elem` reservedWords -> Just ReservedWord
        _ -> Nothing
  _ -> Just NotAValidName
  where
    caseOf x
      | isUpper x = Just Uppercase
      | startsVarId x = Just Lowercase
      | otherwise = Nothing
    inName x = isAlphaNum x || x == '_' || x == '\''

-- | The words a built lowercase name can't be.
reservedWords :: [String]
reservedWords =
  [ "case",
    "class",
    "data",
    "default",
    "deriving",
    "do",
    "else",
    "foreign",
    "if",
    "import",
    "in",
    "infix",
    "infixl",
    "infixr",
    "instance",
    "let",
    "module",
    "newtype",
    "of",
    "then",
    "type",
    "where",
    "forall",
    "_",
    "macro",
    "expand"
  ]

-- * Unused parameters

-- | UnusedMacroParameter for each head variable written once in the head
-- (in head order) and placeholder (in source order) that neither the
-- body nor a name expression uses. A head variable written more than
-- once is a test, which counts as a use. Names that start with @_@ are
-- left out.
unusedParameters :: [Variable] -> NameBindings -> Body -> [Diagnostic]
unusedParameters occurrences (NameBindings bs) body =
  [ unused v.name HeadVariable
  | v <- occurrences,
    idle v.name,
    not (Set.member (spellingOf v.name) repeated)
  ]
    ++ [ unused nb.placeholder Placeholder
       | nb <- sortBy (\x y -> leftmost_smallest x.at y.at) bs,
         idle nb.placeholder
       ]
  where
    used = spellingsIn body <> Set.fromList (concatMap (namesUsed . (.value)) bs)
    idle n =
      not (Set.member (spellingOf n) used)
        && take 1 (occNameString (rdrNameOcc (unLoc n))) /= "_"
    repeated =
      Map.keysSet . Map.filter (> 1) $
        Map.fromListWith (+) [(spellingOf v.name, 1 :: Int) | v <- occurrences]
    unused n k =
      UnusedMacroParameter
        MkUnusedMacroParameter {at = getLocA n, name = unLoc n, kind = k}

-- * Names

-- | How a name is written.
spellingOf :: LocatedN RdrName -> LexicalFastString
spellingOf n = LexicalFastString (occNameFS (rdrNameOcc (unLoc n)))

-- | Whether a name is this unqualified word.
isWord :: String -> RdrName -> Bool
isWord w r = case r of
  Unqual o -> occNameString o == w
  _ -> False

-- | Whether a placeholder is uppercase.
isUpperName :: LocatedN RdrName -> Bool
isUpperName n = isDataOcc (rdrNameOcc (unLoc n))

-- | The sort of a placeholder.
sortOf :: PlaceholderKind -> Sort
sortOf k = Leaf $ case k of
  NamePlaceholder Lowercase -> VarSort
  NamePlaceholder Uppercase -> ConSort
  StringPlaceholder -> StrSort

-- | MalformedNameBinding.
malformedAt :: BindingProblem -> Diagnostic
malformedAt p = MalformedNameBinding MkMalformedNameBinding {problem = p}

-- | MalformedNameBinding, as the only error.
malformed :: BindingProblem -> Checked a
malformed = Left . pure . malformedAt

-- | A part that is not of the form of a name binding.
notABinding :: SrcSpan -> Checked a
notABinding = malformed . NotANameBinding
