{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Unit tests of how GHC parses @Spread@ in a pattern. The shape of
-- the tree is all the plugin has to tell one form from another, so
-- these tests should catch a GHC that changes it. Shapes are compared
-- as "Macrame.Internal.Compat" gives them, and without some details:
-- type arguments, field labels and the values of literals.
module Spec.SpreadPattern
  ( -- * Tests
    spreadPatternTests,
  )
where

import Data.Data (Data, cast, gmapQ, showConstr, toConstr)
import Data.List (intercalate)
import Data.Maybe (isJust)
import GHC.Hs (GhcPs, HsBind, HsBindLR (..), LHsCmd, LHsExpr, LPat, Match, Pat (..))
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (unLoc)
import GHC.Unit.Module (moduleNameString)
import Macrame.Internal.Compat (ConArgs (..), conPatArgs)
import Spec.Parse (parseDeclarationText, parseModuleText)
import Spec.Session (Toolchain)
import Spec.Test (Test (..), Verdict (..))

-- * Types

-- | Where a form is written in the clause.
data Source
  = -- | @macro m \<text\> = 0@
    InHead String
  | -- | @macro m v = \<text\>@
    InExpression String
  | -- | @macro m v = [d| \<text\> |]@
    InDeclarations String

-- | What a pattern belongs to.
data Owner = PatternBinding | PatternSynonym | Other
  deriving (Eq, Show)

-- | An outermost pattern that contains @Spread@, as 'render' shows it.
data Found = Found {owner :: Owner, pattern_ :: String}
  deriving (Eq, Show)

-- | A form and the patterns expected in its tree.
data Form = Form {title :: String, source :: Source, want :: [Found]}

-- * Tests

-- | All the forms, and a check of the parsing helper.
spreadPatternTests :: Toolchain -> [Test]
spreadPatternTests tc =
  recordedError tc : map (parses tc) (operands ++ places ++ bindings)

-- | Parse the clause of a form in a module and as a stored clause, and
-- compare the patterns.
parses :: Toolchain -> Form -> Test
parses tc form =
  Test ("spread pattern: " ++ form.title) $ do
    inModule <- parseModuleText tc extensions text
    stored <- parseDeclarationText tc extensions text
    pure $ case (found <$> inModule, found <$> stored) of
      (Just a, Just b) | a == form.want, b == form.want -> Passed
      (a, b) ->
        FailedWith . unlines $
          [ text,
            "expected:      " ++ show form.want,
            "in a module:   " ++ maybe "parse error" show a,
            "stored clause: " ++ maybe "parse error" show b
          ]
  where
    text = clause form.source

-- | GHC records this error and still returns a module.
recordedError :: Toolchain -> Test
recordedError tc = Test "spread pattern: a recorded error is a parse error" $ do
  got <- parseModuleText tc [] "f = g do x"
  pure $ case got of
    Nothing -> Passed
    Just _ -> FailedWith "the module parsed"

-- | The extensions that some of the forms need.
extensions :: [String]
extensions =
  [ "Arrows",
    "LambdaCase",
    "PatternSynonyms",
    "TemplateHaskell",
    "TypeAbstractions",
    "ViewPatterns"
  ]

-- | The text of the clause.
clause :: Source -> String
clause s = case s of
  InHead t -> "macro m " ++ t ++ " = 0"
  InExpression t -> "macro m v = " ++ t
  InDeclarations t -> "macro m v = [d| " ++ t ++ " |]"

-- * Forms

-- | What @Spread@ is applied to.
operands :: [Form]
operands =
  [ operand "Spread xs" "Spread[xs]",
    operand "Spread _" "Spread[_]",
    operand "Spread Xs" "Spread[Xs[]]",
    operand "Spread M.xs" "Spread[M.xs]",
    operand "Spread M.Xs" "Spread[M.Xs[]]",
    operand "Spread (a, b)" "Spread[tuple(a, b)]",
    operand "Spread !x" "Spread[bang(x)]",
    operand "Spread ~x" "Spread[lazy(x)]",
    operand "Spread x@y" "Spread[as(x, y)]",
    operand "Spread (x :: T)" "Spread[(sig(x))]",
    operand "Spread (f -> x)" "Spread[(view(x))]",
    operand "Spread 1" "Spread[number]",
    operand "Spread" "Spread[]",
    operand "Spread a b" "Spread[a, b]",
    operand "Spread ()" "Spread[exact ()[]]",
    operand "Spread []" "Spread[exact [][]]",
    operand "Spread \"s\"" "Spread[literal]",
    operand "Spread C{}" "Spread[C{}]",
    operand "Spread (xs)" "Spread[(xs)]",
    operand "Spread @t x" "Spread@",
    operand "Spread (+)" "Spread[+]",
    operand "Spread (:+)" "Spread[:+[]]"
  ]
  where
    operand text shape =
      alternative ("operand " ++ text) ("C (" ++ text ++ ")") ("C[(" ++ shape ++ ")]")

-- | Where the pattern is, except in pattern bindings and pattern
-- synonyms.
places :: [Form]
places =
  [ Form "clause head" (InHead "(Spread xs)") [other "(Spread[xs])"],
    alternative "alternative" "C (Spread xs)" inC,
    expression "\\case" "\\case C (Spread xs) -> 0" inC,
    expression "\\cases" "\\cases (C (Spread xs)) y -> 0" ("(" ++ inC ++ ")"),
    expression "lambda" "\\(C (Spread xs)) -> 0" ("(" ++ inC ++ ")"),
    declaration "function equation" "f (C (Spread xs)) = 0" ("(" ++ inC ++ ")"),
    expression "do generator" "do { C (Spread xs) <- v; w }" inC,
    expression "comprehension" "[0 | C (Spread xs) <- v]" inC,
    expression "pattern guard" "case v of { y | C (Spread xs) <- y -> 0 }" inC,
    Form
      "two in a tuple"
      (InExpression "case v of { (C (Spread xs), D (Spread ys)) -> 0 }")
      [other "tuple(C[(Spread[xs])], D[(Spread[ys])])"],
    alternative "among other arguments" "C a (Spread xs) _" "C[a, (Spread[xs]), _]",
    alternative
      "two arguments"
      "C (Spread xs) (Spread ys)"
      "C[(Spread[xs]), (Spread[ys])]",
    alternative "qualified constructor" "M.C (Spread xs)" "M.C[(Spread[xs])]",
    alternative "type argument" "C @t (Spread xs)" "C@",
    alternative "two parentheses" "C ((Spread xs))" "C[((Spread[xs]))]",
    declaration "infix equation, in a constructor" "C (Spread xs) <+> y = 0" inC,
    alternative
      "Each, flat"
      "Each C (Spread xs) | i <- is"
      "Each[C[], (Spread[xs])]",
    alternative
      "Each, in parentheses"
      "Each (C (Spread xs)) | i <- is"
      "Each[(C[(Spread[xs])])]",
    declaration
      "each equation"
      "each f (C (Spread xs)) | i <- is = 0"
      ("(" ++ inC ++ ")"),
    declaration "function argument" "f (Spread xs) = 0" "(Spread[xs])",
    expression "lambda argument" "\\(Spread xs) -> 0" "(Spread[xs])",
    declaration "infix equation, left" "Spread xs <+> y = 0" "Spread[xs]",
    declaration "infix equation, right" "y <+> Spread xs = 0" "Spread[xs]",
    declaration
      "infix equation, in parentheses"
      "(Spread xs <+> y) z = 0"
      "Spread[xs]",
    alternative "whole alternative" "Spread xs" "Spread[xs]",
    alternative "tuple" "(Spread xs, y)" "tuple(Spread[xs], y)",
    alternative "list" "[Spread xs, y]" "list(Spread[xs], y)",
    alternative "record" "C{f = Spread xs}" "C{Spread[xs]}",
    alternative "infix constructor, left" "Spread xs :+ y" ":+<Spread[xs], y>",
    alternative "infix constructor, right" "y :+ Spread xs" ":+<y, Spread[xs]>",
    alternative "backticks, left" "Spread xs `C` y" "C<Spread[xs], y>",
    alternative "backticks, right" "y `C` Spread xs" "C<y, Spread[xs]>",
    alternative "bang" "C !(Spread xs)" "C[bang((Spread[xs]))]",
    alternative "lazy" "C ~(Spread xs)" "C[lazy((Spread[xs]))]",
    alternative "as" "C a@(Spread xs)" "C[as(a, (Spread[xs]))]",
    alternative "view pattern" "C (f -> Spread xs)" "C[(view(Spread[xs]))]",
    alternative "signature" "C (Spread xs :: T)" "C[(sig(Spread[xs]))]",
    expression
      "proc argument"
      "proc (C (Spread xs)) -> f -< xs"
      ("(" ++ inC ++ ")"),
    expression "do in proc" "proc y -> do { C (Spread xs) <- f -< y; g -< xs }" inC,
    expression "case in proc" "proc y -> case y of { C (Spread xs) -> f -< xs }" inC,
    expression "splice" "$(f (\\(C (Spread xs)) -> 0))" ("(" ++ inC ++ ")"),
    expression "typed splice" "$$(f (\\(C (Spread xs)) -> 0))" ("(" ++ inC ++ ")"),
    expression "generator of each" "each [y | C (Spread xs) <- ys]" inC,
    declaration
      "generator of an each equation"
      "each f y | C (Spread xs) <- ys = 0"
      inC,
    expression
      "generator of an Each alternative"
      "case v of { Each D | C (Spread xs) <- ys -> 0 }"
      inC
  ]

-- | Pattern bindings and pattern synonyms.
bindings :: [Form]
bindings =
  [ Form "let" (InExpression "let { C (Spread xs) = v } in 0") binding,
    Form
      "let, whole pattern"
      (InExpression "let { Spread xs = v } in 0")
      [Found PatternBinding "Spread[xs]"],
    Form "let in do" (InExpression "do { let { C (Spread xs) = v }; w }") binding,
    Form "where" (InExpression "0 where { C (Spread xs) = v }") binding,
    Form "top-level pattern binding" (InDeclarations "C (Spread xs) = v") binding,
    Form
      "pattern binding in a class"
      (InDeclarations "class K a where { C (Spread xs) = v }")
      binding,
    Form
      "pattern binding in an instance"
      (InDeclarations "instance K T where { C (Spread xs) = v }")
      binding,
    Form
      "pattern synonym, both ways"
      (InDeclarations "pattern P xs = C (Spread xs)")
      synonym,
    Form
      "pattern synonym, one way"
      (InDeclarations "pattern P xs <- C (Spread xs)")
      synonym,
    declaration
      "pattern synonym, where"
      "pattern P x <- C x where { P (Spread xs) = C xs }"
      "(Spread[xs])"
  ]
  where
    binding = [Found PatternBinding inC]
    synonym = [Found PatternSynonym inC]

-- | How @C (Spread xs)@ is shown.
inC :: String
inC = "C[(Spread[xs])]"

other :: String -> Found
other = Found Other

-- | A pattern, with its guards if any, in an alternative.
alternative :: String -> String -> String -> Form
alternative title text = expression title ("case v of { " ++ text ++ " -> 0 }")

expression :: String -> String -> String -> Form
expression title text shape = Form title (InExpression text) [other shape]

declaration :: String -> String -> String -> Form
declaration title text shape = Form title (InDeclarations text) [other shape]

-- * Reading the tree

-- | The outermost patterns that contain @Spread@, in order.
found :: (Data a) => a -> [Found]
found = go Other
  where
    go :: (Data b) => Owner -> b -> [Found]
    go o x
      | Just p <- cast x = [Found o (render p) | hasSpread p]
      | Just b <- cast x = concat (gmapQ (go (bindOwner o b)) x)
      | isMatch x = concat (gmapQ (go Other) x)
      | otherwise = concat (gmapQ (go o) x)

-- | What the patterns right under a binding belong to.
bindOwner :: Owner -> HsBind GhcPs -> Owner
bindOwner o b = case b of
  PatBind {} -> PatternBinding
  PatSynBind {} -> PatternSynonym
  _ -> o

-- | Is it an equation, a lambda or an alternative?
isMatch :: (Data a) => a -> Bool
isMatch x = is @(Match GhcPs (LHsExpr GhcPs)) || is @(Match GhcPs (LHsCmd GhcPs))
  where
    is :: forall m. (Data m) => Bool
    is = isJust (cast @_ @m x)

hasSpread :: (Data a) => a -> Bool
hasSpread x = case cast x of
  Just n -> occNameString (rdrNameOcc n) == "Spread"
  Nothing -> or (gmapQ hasSpread x)

-- | A pattern as text. Parentheses are shown only where the tree has
-- them. An unknown pattern is shown as its constructor.
render :: Pat GhcPs -> String
render p = case p of
  VarPat _ n -> name (unLoc n)
  WildPat _ -> "_"
  ConPat _ c args -> constructor (name (unLoc c)) args
  ParPat _ q -> "(" ++ inner q ++ ")"
  BangPat _ q -> "bang(" ++ inner q ++ ")"
  LazyPat _ q -> "lazy(" ++ inner q ++ ")"
  AsPat _ n q -> "as(" ++ name (unLoc n) ++ ", " ++ inner q ++ ")"
  ViewPat _ _ q -> "view(" ++ inner q ++ ")"
  SigPat _ q _ -> "sig(" ++ inner q ++ ")"
  TuplePat _ qs _ -> "tuple(" ++ commas (map inner qs) ++ ")"
  ListPat _ qs -> "list(" ++ commas (map inner qs) ++ ")"
  NPat {} -> "number"
  LitPat {} -> "literal"
  _ -> showConstr (toConstr p)
  where
    constructor c args = case conPatArgs args of
      PrefixArgs qs -> c ++ "[" ++ commas (map inner qs) ++ "]"
      InfixArgs l r -> c ++ "<" ++ inner l ++ ", " ++ inner r ++ ">"
      RecordArgs -> c ++ "{" ++ commas (map render (outermost args)) ++ "}"
      TypeArgs -> c ++ "@"

inner :: LPat GhcPs -> String
inner = render . unLoc

commas :: [String] -> String
commas = intercalate ", "

-- | The outermost patterns in a piece of syntax.
outermost :: (Data a) => a -> [Pat GhcPs]
outermost x = case cast x of
  Just p -> [p]
  Nothing -> concat (gmapQ outermost x)

name :: RdrName -> String
name n = case n of
  Unqual o -> occNameString o
  Qual m o -> moduleNameString m ++ "." ++ occNameString o
  Orig _ o -> "orig " ++ occNameString o
  Exact _ -> "exact " ++ occNameString (rdrNameOcc n)
