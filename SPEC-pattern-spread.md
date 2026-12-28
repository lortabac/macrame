# Proposal: fresh names and `Spread` in a pattern

**Status:** proposal, not part of SPEC.md yet. Nothing is implemented
and nothing here has been tried: the design was judged by reading
SPEC.md and the current code. Section numbers refer to SPEC.md, except
where "above" or "below" is said. The names `Local` and
`FreshNameScope` are provisional.


## 1. Summary

Today no macro can bind the fields of a positional constructor
(section 13, "Spreading in a pattern"). The pattern `Rect a b` needs
one sub-pattern per field, and nothing repeats inside a pattern. It
also needs one new name per field, and nothing makes those.

This proposal adds both:

- `freshLocals list` makes one fresh name per element of a list;
- `Spread xs`, as an argument of a constructor pattern, binds them.

```haskell
renderEqs :: Macro (Var -> [Constr] -> Decls)
macro renderEqs f (PosCon C tys : cs) = [d|
    f (C (Spread xs)) = unwords (label : each [ show x | x <- xs ])
    expand renderEqs f cs
  |]
  where
    label = show C
    xs    = freshLocals tys

-- for PosCon Rect [Double, Double], with f = renderShape:
renderShape (Rect x1 x2) = unwords ("Rect" : [show x1, show x2])
```

(`x1` and `x2` stand for fresh names; below 3 says how they are
spelled.)

It also relaxes one rule that is already there: where the elements of
a `spread` are code, it accepts a list of any sort that a hole there
accepts (below 4). So `C (spread xs)` rebuilds what `C (Spread xs)`
took apart, and `[spread xs]` passes the names to another macro.

The first version is small on purpose. Three limits keep it small, and
each can be lifted later (below 7):

- a fresh name stays in the clause that makes it;
- `Spread` binds only in the arguments of a constructor pattern;
- `freshLocals` gives names only, not names paired with the elements.


## 2. Fresh names

A new form of binding, in the `where` part of a clause and in a `let`
qualifier of a loop (section 7):

```haskell
xs = freshLocals list
```

- `list` is a head variable or a loop variable of a list sort `[S]`.
  Only its length is read. A variable of another sort is
  `SortMismatch`. Anything else is `MalformedNameBinding`: a list
  written out, an `expand`, an `each [ … ]`, another fresh list. The
  `where` part holds no terms today, and this keeps it so (below 7).
- `xs` is a placeholder, called a *fresh list*. It is lowercase
  (`MalformedNameBinding` otherwise). It follows the rules of every
  placeholder: it cannot have the name of a variable or of another
  placeholder in scope, and one that is used nowhere is
  `UnusedMacroParameter`.
- Its value is a list of fresh names, one per element of `list`. An
  empty list gives an empty list.
- `freshLocals` is not a Haskell function. Like `show`, it is allowed
  only at the top of a binding, applied to one operand, and needs no
  import (`MalformedNameBinding` otherwise). A fresh list cannot be
  used in a name expression (`SortMismatch`).
- Two bindings are two fresh lists, even with the same name, as in
  the `let`s of two loops that are not inside each other.
- The binding is evaluated at each expansion, with the other name
  bindings (section 6, step 2). In a `let` of a loop it is evaluated
  once per element, so each copy gets names of its own.

**The sort of a fresh name.** A fresh name has a leaf sort of its own,
`Local`. A fresh list has the sort `[Local]`.

- `Local` cannot be written in a signature, and `Macrame` does not
  export it. So no macro takes or gives a fresh name as such. The name
  appears only in messages.

**What a fresh list can do.** Three things, and nothing else
(`SortMismatch`):

- be the operand of a `Spread` in a pattern (below 3), which binds its
  names;
- be the list of a generator, `x <- xs`. The pattern is one that a
  leaf sort allows and that cannot fail: a variable, `_` or an
  as-pattern of those. The loop variable `x` has the sort `Local`;
- be the operand of a `spread` whose elements are expressions
  (below 4), which puts its names there as variables: `C (spread xs)`
  in code, `[spread xs]` in a list read against `[Expr]`.

The last two *read* the list.

**What a fresh name can do.** One thing: stand in an expression, as a
variable. So in the table of holes (section 6) the row "Expression"
accepts `Local` too. A fresh name cannot be a binder, a pattern
variable, a field, a type or a part of a name expression
(`SortMismatch`). It binds only through `Spread`.

In an argument of an `expand`, a fresh name is treated like a local
binder of the body (section 6): it is an `Expr`, and is accepted at no
other sort (`SortMismatch`). At a position whose sort is a variable it
determines nothing, like an identifier (section 4), and is read
against the sort that the other terms determine, which must be
`Expr`. So a sort variable never stands for `Local`.

A whole list is passed as an `[Expr]` by spreading it into a list
written out:

```haskell
expand allEqual [spread xs] [spread ys]
```

A fresh list is not an `[Expr]`, since sorts are compared by equality
(section 3), so it cannot be the argument itself. `[spread xs]` is a
new list, whose elements are read as code.


## 3. `Spread` in a pattern

One more row in the table of spreads (section 7):

| Position | Written | `xs` must be |
|---|---|---|
| Argument of a constructor pattern | `C a (Spread xs)` | `[Local]` |

- The word is capitalised, because only an uppercase word parses in
  front of an argument in a pattern.
- It stands for one variable pattern per name of the list, in order.
  An empty list contributes nothing: `C (Spread xs)` is then the
  pattern `C`.
- The operand is a fresh list, written as a bare word. A variable or
  a placeholder of another sort is `SortMismatch`, as for every
  spread. An operand that is not a bare word is `MalformedSpread`.
- Each name is bound as a plain variable. There is no strictness
  mark, no type annotation and no sub-pattern per field.
- The constructor is written in prefix form. It can be a fixed
  constructor, an uppercase variable or an uppercase placeholder.
- Fixed patterns can stand on either side: `C a (Spread xs) _`. Two
  spreads can stand in one pattern, with two lists:
  `C (Spread xs) (Spread ys)`.
- The pattern can stand wherever the body has a pattern: in a case
  alternative, a lambda, a function equation, a `let` or `do`
  binding, and inside another pattern, as in
  `(C (Spread xs), D (Spread ys))`. It works in the loop forms too:
  `Each C (Spread xs) | … -> e` and `each f (C (Spread xs)) | … = e`.
- In any other place of a pattern, `Spread` stays an error
  (`MalformedSpread`): as a function argument (`f (Spread xs) = …`,
  `\(Spread xs) -> …`), in a tuple or a list pattern, in a record
  pattern, in an infix constructor pattern, or under `!`, `~`, `@`, a
  view pattern or a signature. `Spread` in the head of a clause is
  not changed either.
- A pattern binding at the top level of a declaration body, or in a
  class or instance body, cannot hold a `Spread` (`MalformedSpread`).
  The names it binds are definitions of the using module, not local
  binders (section 6), and a fresh name never defines anything there.
- Nor can a pattern inside a form that the hygiene rule does not look
  into (`MalformedSpread`): arrow notation, a Template Haskell splice,
  a pattern synonym declaration.

**Scope.** A fresh list is bound like a variable of the pattern where
its `Spread` stands. Three rules, all checked when the macro is
defined (`FreshNameScope`):

- A fresh list is the operand of at most one `Spread` in the clause.
  The count is of what is written: a `Spread` inside a loop is one,
  and its copies have scopes of their own.
- A fresh list that something reads, a generator or a `spread`, is
  the operand of a `Spread`.
- Everything that reads the list is written inside the scope of that
  pattern, by Haskell's scoping rules, as the hygiene rule reads them
  (section 6). Nothing inside arrow notation or a Template Haskell
  splice is in scope, since the rule does not look there. A loop
  variable of sort `Local` cannot be written inside those forms
  either. A fresh name that gets there as an `Expr`, through
  `[spread xs]` or through a macro, is not checked, like a local
  binder passed as an `Expr` today: GHC reports what is wrong.

```haskell
macro bad (PosCon C tys) =
    (\(C (Spread xs)) -> 0, C (spread xs))   -- error: outside the lambda
  where xs = freshLocals tys
```

A fresh list that a pattern binds and nothing reads is allowed. It is
of little use: `C{}` already matches a constructor with any number of
fields.

The check needs nothing but the clause. A fresh name leaves the reach
of the check only as an `Expr`: inside an argument, or in a loop
variable over `[spread xs]`. The expansion of a use lands where the
use is written, and the copies of a loop where the loop is, and both
are inside the scope.

**Spelling.** A fresh name is spelled `_xs%n`: the placeholder as
written, then a number, from the same counter as the fresh names of
local binders (section 6). So:

- the name cannot be written in source code, and nothing can capture
  it or be captured by it;
- the number is unique within the expansion of one outermost use, as
  for local binders. That is enough, because a fresh name is always
  local;
- GHC does not report it as unused, since it starts with an
  underscore (section 11);
- a fresh name is identical only to itself (section 5).

The hygiene rule itself does not change. The other binders of the
pattern, as `a` in `C a (Spread xs)`, are renamed as before. A fresh
name is always fresh: the forms that make a local binder keep its
name (a record wildcard, arrow notation, a quasi-quote, a Template
Haskell splice) have no effect on it. A fresh list cannot be bound or
read inside arrow notation or a splice (above).


## 4. `spread` takes what a hole takes

Today each row of the table of spreads takes a list of one sort: a
`spread` in an expression takes an `[Expr]`, and `f (spread vars)`
with a `[Var]` is rejected, though a single `Var` can stand in an
expression (section 6, the table of holes). The rule becomes:

**Where the elements of a `spread` are expressions or types, it
accepts a list of any sort that a hole there accepts.**

| Position | `xs` can be |
|---|---|
| Argument of an application, element of a list expression, component of a tuple expression | `[Expr]`, `[Var]`, `[Con]`, `[Str]`, `[Local]` |
| Element of a list read against `[Expr]` | The same. |
| Argument of a type, positional field of a constructor, component of a tuple type, element of a list in a type, `deriving` list, context | `[Ty]`, `[Var]`, `[Con]` |
| Element of a list read against `[Ty]` | The same. |

```haskell
f (C (Spread xs)) = C (spread xs)                  -- rebuilds the value
f (C (Spread xs)) = g (spread xs)                  -- passes the fields to g
f (C (Spread xs)) = expand m [spread xs]           -- passes them to a macro
```

- Each element stands where the `spread` is, as a hole of its sort
  would (section 6). A lowercase name in a type is a type variable.
- This is not a conversion. The list keeps its sort: with `vars` of
  sort `[Var]`, `expand m vars` is still rejected where `m` takes an
  `[Expr]`, and so is `vars` as a body. `[spread vars]` is accepted:
  it is a new list, whose elements are read as code, like
  `each [ v | v <- vars ]` today.
- In a list of terms, the rule holds only at `[Expr]` and `[Ty]`. A
  list read against any other sort `[S]` takes exactly `[S]`, as
  today: its elements are not code.
- At a parameter of sort `[a]`, the variable is determined first
  (section 4). The operand of a `spread` determines it like any other
  term, with the sort of its elements; the plugin does this today,
  though section 4 does not say it. So the first term decides, and the
  rule applies after that: with `es` of sort `[Expr]`,
  `[spread es, spread vars]` is accepted with `a` as `Expr`, and
  `[spread vars, spread es]` is rejected with `a` as `Var`. Single
  elements behave the same way today.
- A fresh list is the exception: it determines nothing, like a fresh
  name (above 2), and is read against what the other terms determine,
  which must be `Expr`. `[spread xs]` alone at `[a]` is
  `AmbiguousSort`.
- In these rows, a list written out or a comprehension, as the
  operand, is read against `[Expr]` or `[Ty]`.
- The tail of a `:` chain is not a `spread`: it takes exactly the
  sort of the list, as today. So `a : vars` is rejected at `[Expr]`;
  write `[a, spread vars]` or `a : [spread vars]`.
- The list of a generator, written out, is read as `[Expr]`
  (section 7). So `y <- [spread vars]` is accepted, and `y` is an
  `Expr`.
- The other rows do not change: record fields take `[Field]`,
  constructors `[Constr]`, a pattern `[Local]`.
- A `spread` of a fresh list reads it, so the scope rules apply
  (above 3). So `[spread xs]` as the whole body of a clause is an
  error: it is outside every pattern.
- Nothing that is accepted today changes its meaning. Some uses that
  were `SortMismatch` are now accepted.


## 5. Worked consumers

Three consumers of the description that `descOf` gives (section 9).
Each takes the constructors one by one with a recursive helper, since
a list of `Constr` can mix `PosCon` and `RecCon` and a loop cannot
choose (section 13). Each helper outputs one equation per constructor,
and the equations are joined (section 9).

**A fold: rendering a value.**

```haskell
render :: Macro (DataDesc -> Decls)
macro render (DataDesc T cons) = [d|
    renderT :: T -> String
    expand renderEqs renderT cons
  |]
  where renderT = "render" ++ T

renderEqs :: Macro (Var -> [Constr] -> Decls)
macro renderEqs _ [] = [d| |]
macro renderEqs f (PosCon C tys : cs) = [d|
    f (C (Spread xs)) = unwords (label : each [ show x | x <- xs ])
    expand renderEqs f cs
  |]
  where
    label = show C
    xs    = freshLocals tys
macro renderEqs f (RecCon C fields : cs) = [d|
    f v@C{} = unwords (label : each [ show (field v) | (field :: _) <- fields ])
    expand renderEqs f cs
  |]
  where label = show C

data Shape = Circle Double | Rect { width, height :: Double } | Empty

expand render (expand descOf Shape)
-- is compiled as (fresh names simplified)
renderShape :: Shape -> String
renderShape (Circle x1) = unwords ("Circle" : [show x1])
renderShape v@Rect{} = unwords ("Rect" : [show (width v), show (height v)])
renderShape Empty = unwords ("Empty" : [])
```

The clause for `PosCon` now reads like the one for `RecCon`: a pattern,
then a loop in an expression.

**Two values: equality.** Two fresh lists, and a helper that walks
them in step.

```haskell
equal :: Macro (DataDesc -> Decls)
macro equal (DataDesc T cons) = [d|
    equalT :: T -> T -> Bool
    expand equalEqs equalT cons
    expand otherwiseFalse equalT cons
  |]
  where equalT = "equal" ++ T

equalEqs :: Macro (Var -> [Constr] -> Decls)
macro equalEqs _ [] = [d| |]
macro equalEqs f (PosCon C tys : cs) = [d|
    f (C (Spread xs)) (C (Spread ys)) =
      expand allEqual [spread xs] [spread ys]
    expand equalEqs f cs
  |]
  where
    xs = freshLocals tys
    ys = freshLocals tys

allEqual :: Macro ([Expr] -> [Expr] -> Expr)
macro allEqual [] []             = True
macro allEqual (x : xs) (y : ys) = x == y && expand allEqual xs ys

otherwiseFalse :: Macro (Var -> [Constr] -> Decls)
macro otherwiseFalse _ []  = [d| |]
macro otherwiseFalse _ [_] = [d| |]
macro otherwiseFalse f _   = [d| f _ _ = False |]

data P = P Int Bool
expand equal (expand descOf P)
-- is compiled as
equalP :: P -> P -> Bool
equalP (P x1 x2) (P y1 y2) = x1 == y1 && (x2 == y2 && True)
```

- `equalEqs` has no clause for `RecCon`, to keep the example short, so
  it gets `IncompleteMacroClauses`. The clause would compare
  `field v == field w`. `bumpEqs` below leaves it out too.
- For a type with no constructors, `render` and `equal` generate a
  signature without equations, which GHC rejects.
- `allEqual` does not cover two lists of different lengths, so it gets
  `IncompleteMacroClauses`. The two lists always have the same length
  here.
- `otherwiseFalse` leaves the last equation out for a type with one
  constructor, where GHC would report it as redundant.

**Types in step: rebuilding a value.** `bump` adds one to every `Int`
field. The helper walks the types and the names together.

```haskell
bumpEqs :: Macro (Var -> [Constr] -> Decls)
macro bumpEqs _ [] = [d| |]
macro bumpEqs f (PosCon C tys : cs) = [d|
    f (C (Spread xs)) = C (spread (expand bumpAll tys [spread xs]))
    expand bumpEqs f cs
  |]
  where xs = freshLocals tys

bumpAll :: Macro ([Ty] -> [Expr] -> [Expr])
macro bumpAll [] []                = []
macro bumpAll (Int : ts) (x : xs) = (x + 1) : expand bumpAll ts xs
macro bumpAll (_ : ts)   (x : xs) = x : expand bumpAll ts xs

-- for PosCon P [Int, Bool], with f = bumpP:
bumpP (P x1 x2) = P (x1 + 1) x2
```

`bumpAll` gets `IncompleteMacroClauses` too, for the same reason as
`allEqual`.

What the three show:

- Reading the fields is direct. The generated code is what a person
  would write.
- Walking two lists in step still needs a recursive helper. That
  limit is not new (section 13), and it is why `freshLocals` does not
  have to give pairs.
- The names reach a helper as `[spread xs]`, by the rule of above 4.


## 6. Errors

| Name | Condition |
|---|---|
| `MalformedNameBinding` | Also: a fresh list with an uppercase name; `freshLocals` anywhere but at the top of a binding, or not applied to one operand; an operand of `freshLocals` that is not a head variable or a loop variable. |
| `MalformedSpread` | Also: a `Spread` in a pattern anywhere but as an argument of a prefix constructor pattern; one in a pattern binding at the top level of a declaration body or in a class or instance body; one inside arrow notation, a Template Haskell splice or a pattern synonym declaration; one whose operand is not a bare word. |
| `SortMismatch` | Also: an operand of `freshLocals` that is not a list; an operand of a pattern `Spread` that is not a fresh list; a fresh list anywhere but as the operand of a pattern `Spread`, the list of a generator or the operand of a `spread` whose elements are expressions; a fresh name anywhere but in an expression, or at any sort but `Expr`. No longer: the operand of a `spread` whose elements are expressions or types, when a hole there accepts the sort of its elements (above 4). |
| `FreshNameScope` (new) | A fresh list that is the operand of more than one `Spread`; one that a generator or a `spread` reads and that is the operand of no `Spread`; a generator over a fresh list, or a `spread` of one, written outside the scope of the pattern that binds it; a generator over a fresh list, a `spread` of one or a loop variable of sort `Local`, written inside arrow notation or a Template Haskell splice. |

All four are decided from the definition alone, so they are reported
when the defining module is compiled (section 3). Nothing new is
reported during expansion.

An error that GHC reports in generated code can name a fresh name, as
it can name a renamed local binder today. It points at the use
(section 12).


## 7. Not in this version

- **`Local` in a signature.** A macro cannot take or give fresh names,
  so a helper cannot build the pattern, and every consumer writes its
  own. Lifting this means giving up the scope check, or finding a
  rule for it across macros.
- **`Spread` in other patterns.** Function arguments, tuples, lists.
  Each needs its own rule for an empty list, as on the expression
  side. A function of n arguments can already be built by recursion.
- **Names paired with the elements.** `freshLocals` could give each name
  with the element it was made for. That is the general problem of
  two lists in step (section 13).
- **A computed list after `freshLocals`.** The operand is a variable. A
  list written out, an `expand` or a comprehension would put terms and
  uses in the `where` part, which holds only names today.
- **Anything but a plain variable per field.** No strictness mark, no
  type annotation, no sub-pattern.
- **`Spread` in a top-level pattern binding**, and inside arrow
  notation, a Template Haskell splice or a pattern synonym
  declaration.
- **A single fresh name in a pattern.** A loop variable of sort
  `Local` cannot be written as a pattern variable. The local binders
  of the body already cover that.
- **Record fields in a pattern**, and everything else of section 13
  that this proposal does not name: no choice per element in a loop,
  no loop over two lists in step, no pattern macros.


## 8. Changes to SPEC.md

- **Section 3**, "Sorts": `Local` is a leaf that has no name in a
  signature. "Checking a clause": step 2 checks fresh bindings too; a
  new step checks the scope of fresh lists.
- **Section 4**, "Sort variables": a fresh name and a fresh list
  determine nothing. The operand of a `spread` joins the terms that
  determine a variable, and the rule of above 4 applies after that.
  "Checking a use": the row for the operand of a `spread` says "the
  list sort required there", which becomes one of the sorts accepted
  there.
- **Section 5**, repeated variables: a fresh name made by `freshLocals` is
  identical only to itself, like one made by the hygiene rule.
- **Section 6**: step 2 evaluates fresh bindings. "Reading a term
  against a sort": a fresh name is accepted only at `Expr`, a fresh
  list only where above 2 says. Table of holes: `Local` in the row
  "Expression", and a row for the argument of a constructor pattern.
  "A fresh name is never used to define or name anything" becomes:
  it is bound only by a `Spread`, in a local pattern. "Hygiene of
  local binders": the paragraph on fresh names of above 3.
- **Section 7**: the opening says a placeholder is a name that the
  macro builds, or a fresh list. "A name binding has the form
  `Placeholder = NameExpr`", and the sorts of a placeholder, get the
  new form, in the `where` part and in a `let` qualifier. A fresh
  list joins the forms of a generator's list, and a list written out
  there can spread a `[Var]` (above 4). A subsection "Fresh
  names" after "Built names" (above 2); the new row and its rules
  under "Spreading" (above 3); the sorts that the rows accept
  (above 4), with "a term of another sort is `SortMismatch`" and
  "this is the only way a list reaches code" reworded to fit; "What
  does not repeat" says "anything in a pattern, but the arguments of
  a constructor".
- **Section 3**, "Sorts are compared by equality": a note that a
  `spread` of expressions or types follows the table of holes.
- **Section 6**, "Reading a term against a sort": the row `[S]` says
  an element can be `spread xs` with `xs` of sort `[S]`; at `[Expr]`
  and `[Ty]` it takes the sorts of above 4.
- **Section 9**, "Limits that are not new": the first item goes. The
  second one stays.
- **Section 11**: "a variable renamed by hygiene never counts" for
  `MacroNameCaptured` covers the names of `freshLocals` too.
- **Section 12**: the errors of above 6.
- **Section 14**: the hygiene paragraph, and the macro tables, which
  store fresh bindings. The rejected alternative "Subsorting" says
  the table of holes covers names in code "and nothing more": it now
  covers the operand of a `spread` too.
- **Section 13**: "Spreading in a pattern" is replaced by the items of
  above 7. Section 15.1 no longer lists "no fresh variables per
  element".
- **Section 16**: `macrame-base` can get consumers for positional
  types. Which ones is not part of this proposal.


## 9. Decisions taken

- A fresh list is bound by at most one `Spread`, though two patterns
  in separate scopes could share one without harm. One is simpler to
  explain and to check.
- The rule of above 4 is the general one, for every sort a hole
  accepts, not an exception for fresh lists. It reaches a list of
  terms at `[Expr]` and `[Ty]`, so that names are passed to a macro
  as `[spread xs]`.
- The word is `freshLocals`, plural, since it gives a list.

No question is open. The names `Local` and `FreshNameScope` are
settled at implementation.


## 10. Implementation notes

From reading the code, not from trying.

- The reader already knows `Spread p` in a pattern, and refuses it. It
  becomes a site of its own, like the spread sites of expressions and
  types.
- The writer gets one more container: the arguments of a constructor
  pattern.
- Expansion already carries the counter of fresh names. A fresh
  binding takes numbers from it.
- The hygiene walk must not take the placeholder of the spread for a
  local binder. It already knows the scope of each pattern, which is
  what the scope check needs.
- A new leaf sort touches the sort checker, matching, the
  exhaustiveness check and the macro tables, a little each.
- Substitution reaches inside arrow notation and splices, but the
  hygiene walk does not. So the refusals of above 3 need a check of
  their own.
- For the rule of above 4, the checker changes in three places: a
  spread site in opaque code; a spread in a list, a tuple or an
  application read as a term in code; and a spread in a list of terms
  at `[Expr]` or `[Ty]`. The first two must give the same answer.
  Expansion and the writer already land and write each element by its
  position. One fixture changes: `listSort` in
  `spread/sort-mismatch`, a `[Var]` spread into a list read against
  `[Expr]`, is accepted.
- There is a fourth place: at a parameter with a sort variable, the
  operand of a `spread` is checked later, once the variable is
  determined, by plain equality. It needs the same rule.
- To verify: that the word `Spread` in a pattern reaches the plugin
  the same way on every supported GHC.
