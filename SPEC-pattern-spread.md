# Proposal: fresh names and `Spread` in a pattern

**Status:** proposal, not part of SPEC.md yet. Nothing is implemented
and nothing here has been tried: the design was judged by reading
SPEC.md and the current code. Section numbers refer to SPEC.md, except
where "below" is said. The names `fresh`, `Local` and `FreshNameScope`
are provisional.


## 1. Summary

Today no macro can bind the fields of a positional constructor
(section 13, "Spreading in a pattern"). The pattern `Rect a b` needs
one sub-pattern per field, and nothing repeats inside a pattern. It
also needs one new name per field, and nothing makes those.

This proposal adds both:

- `fresh list` makes one fresh name per element of a list;
- `Spread xs`, as an argument of a constructor pattern, binds them.

```haskell
renderEqs :: Macro (Var -> [Constr] -> Decls)
macro renderEqs f (PosCon C tys : cs) = [d|
    f (C (Spread xs)) = unwords (label : each [ show x | x <- xs ])
    expand renderEqs f cs
  |]
  where
    label = show C
    xs    = fresh tys

-- for PosCon Rect [Double, Double], with f = renderShape:
renderShape (Rect x1 x2) = unwords ("Rect" : [show x1, show x2])
```

(`x1` and `x2` stand for fresh names; below 3 says how they are
spelled.)

The first version is small on purpose. Three limits keep it small, and
each can be lifted later (below 6):

- a fresh name stays in the clause that makes it;
- `Spread` binds only in the arguments of a constructor pattern;
- `fresh` gives names only, not names paired with the elements.


## 2. Fresh names

A new form of binding, in the `where` part of a clause and in a `let`
qualifier of a loop (section 7):

```haskell
xs = fresh list
```

- `list` is a term of a list sort `[S]`, in the forms a generator
  accepts (section 7): a variable, a list written out, a `:` chain, an
  `expand`, an `each [ … ]`. Only its length is read. It can be
  another fresh list. A term of another sort is `SortMismatch`.
- `xs` is a placeholder, called a *fresh list*. It is lowercase
  (`MalformedNameBinding` otherwise). It follows the rules of every
  placeholder: it cannot have the name of a variable or of another
  placeholder in scope, and one that is used nowhere is
  `UnusedMacroParameter`.
- Its value is a list of fresh names, one per element of `list`. An
  empty list gives an empty list.
- `fresh` is not a Haskell function. Like `show`, it is allowed only
  at the top of a binding, and needs no import. A fresh list cannot be
  used in a name expression (`SortMismatch`).
- The binding is evaluated at each expansion, with the other name
  bindings (section 6, step 2). In a `let` of a loop it is evaluated
  once per element, so each copy gets names of its own.

**The sort of a fresh name.** A fresh name has a leaf sort of its own,
`Local`. A fresh list has the sort `[Local]`.

- `Local` cannot be written in a signature, and `Macrame` does not
  export it. So no macro takes or gives a fresh name as such. The name
  appears only in messages.
- A sort variable never stands for `Local` or for a sort that holds
  it.

**What a fresh list can do.** Two things, and nothing else
(`SortMismatch`):

- be the operand of a `Spread` in a pattern (below 3), which binds its
  names;
- be the list of a generator, `x <- xs`. The pattern is a variable or
  `_`. The loop variable `x` has the sort `Local`.

**What a fresh name can do.** One thing: stand in an expression, as a
variable. So in the table of holes (section 6) the row "Expression"
accepts `Local` too. A fresh name cannot be a binder, a pattern
variable, a field, a type or a part of a name expression
(`SortMismatch`). It binds only through `Spread`.

A fresh name can be passed to another macro as an `Expr`, like a local
binder of the body (section 6). A whole list is passed as an `[Expr]`
with a comprehension:

```haskell
expand allEqual (each [ x | x <- xs ]) (each [ y | y <- ys ])
```

The same comprehension is the operand of a `spread` in an expression:
`C (spread (each [ x | x <- xs ]))`. A fresh list is not an `[Expr]`,
since sorts are compared by equality (section 3). Below 8 asks
whether that should be relaxed.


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
- The operand is a fresh list, written as a bare word. Anything else
  is `MalformedSpread`.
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

**Scope.** A fresh list is bound like a variable of the pattern where
its `Spread` stands. Two rules, both checked when the macro is
defined (`FreshNameScope`):

- A fresh list that is the list of a generator is the operand of
  exactly one `Spread` in the clause. One that no pattern binds, or
  that two patterns bind, is an error.
- Every generator over the list is written inside the scope of that
  pattern, by Haskell's scoping rules, as the hygiene rule reads them
  (section 6).

```haskell
macro bad (PosCon C tys) =
    (\(C (Spread xs)) -> 0, each [ x | x <- xs ])   -- error: outside the lambda
  where xs = fresh tys
```

A fresh list that a pattern binds and nothing reads is fine:
`C (Spread xs) -> …` then only says how many fields there are.

The check needs nothing but the clause, because a fresh name cannot
leave it except as an `Expr` inside an argument, and the expansion of
that use lands where the use is written.

**Spelling.** A fresh name is spelled `_xs%n`: the placeholder as
written, then a number, from the same counter as the fresh names of
local binders (section 6). So:

- the name cannot be written in source code, and nothing can capture
  it or be captured by it;
- two expansions of one clause never share a name;
- GHC does not report it as unused, since it starts with an
  underscore (section 11);
- a fresh name is identical only to itself (section 5).

The hygiene rule itself does not change. The other binders of the
pattern, as `a` in `C a (Spread xs)`, are renamed as before. A fresh
name is always fresh: the forms that make a local binder keep its
name (a record wildcard, arrow notation, a quasi-quote, a Template
Haskell splice) have no effect on it. Code inside such a form cannot
refer to a fresh name.


## 4. Worked consumers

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
    xs    = fresh tys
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
      expand allEqual (each [ x | x <- xs ]) (each [ y | y <- ys ])
    expand equalEqs f cs
  |]
  where
    xs = fresh tys
    ys = fresh tys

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

- `equalEqs` has no clause for `RecCon`, to keep the example short. It
  would compare `field v == field w`.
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
    f (C (Spread xs)) = C (spread (expand bumpAll tys (each [ x | x <- xs ])))
    expand bumpEqs f cs
  |]
  where xs = fresh tys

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
  limit is not new (section 13), and it is why `fresh` does not have
  to give pairs.
- `each [ x | x <- xs ]` is written three times. See below 8.


## 5. Errors

| Name | Condition |
|---|---|
| `MalformedNameBinding` | Also: a fresh list with an uppercase name. |
| `MalformedSpread` | Also: a `Spread` in a pattern anywhere but as an argument of a prefix constructor pattern; one whose operand is not a fresh list written as a bare word. |
| `SortMismatch` | Also: an operand of `fresh` that is not a list; a fresh list anywhere but as the operand of a pattern `Spread` or the list of a generator; a fresh name anywhere but in an expression; a pattern other than a variable or `_` in a generator over a fresh list. |
| `FreshNameScope` (new) | A fresh list that is the list of a generator and is bound by no `Spread`, or by more than one; a generator over a fresh list written outside the scope of the pattern that binds it. |

All four are decided from the definition alone, so they are reported
when the defining module is compiled (section 3). Nothing new is
reported during expansion.

An error that GHC reports in generated code can name a fresh name, as
it can name a renamed local binder today. It points at the use
(section 12).


## 6. Not in this version

- **`Local` in a signature.** A macro cannot take or give fresh names,
  so a helper cannot build the pattern, and every consumer writes its
  own. Lifting this means giving up the scope check, or finding a
  rule for it across macros.
- **`Spread` in other patterns.** Function arguments, tuples, lists.
  Each needs its own rule for an empty list, as on the expression
  side. A function of n arguments can already be built by recursion.
- **Names paired with the elements.** `fresh` could give each name
  with the element it was made for. That is the general problem of
  two lists in step (section 13).
- **A single fresh name in a pattern.** A loop variable of sort
  `Local` cannot be written as a pattern variable. The local binders
  of the body already cover that.
- **Record fields in a pattern**, and everything else of section 13
  that this proposal does not name: no choice per element in a loop,
  no loop over two lists in step, no pattern macros.


## 7. Changes to SPEC.md

- **Section 3**, "Checking a clause": step 2 checks fresh bindings
  too; a new step checks the scope of fresh lists.
- **Section 5**, repeated variables: a fresh name made by `fresh` is
  identical only to itself, like one made by the hygiene rule.
- **Section 6**: step 2 evaluates fresh bindings. "Reading a term
  against a sort": a fresh name is accepted only at `Expr`, a fresh
  list only where below 2 says. Table of holes: `Local` in the row
  "Expression", and a row for the argument of a constructor pattern.
  "Hygiene of local binders": the paragraph on fresh names of below 3.
- **Section 7**: a subsection "Fresh names" after "Built names"
  (below 2); the new row and its rules under "Spreading" (below 3);
  "What does not repeat" says "anything in a pattern, but the
  arguments of a constructor".
- **Section 9**, "Limits that are not new": the first item goes. The
  second one stays.
- **Section 12**: the errors of below 5.
- **Section 13**: "Spreading in a pattern" is replaced by the items of
  below 6. Section 15.1 no longer lists "no fresh variables per
  element".
- **Section 16**: `macrame-base` can get consumers for positional
  types. Which ones is not part of this proposal.


## 8. Open questions

1. **Should a `spread` in an expression accept a fresh list?** Then
   `C (spread xs)` rebuilds what `C (Spread xs)` took apart, and
   `[spread xs]` is the list of the fields. It is an exception to
   "sorts are compared by equality": `f (spread vars)` with a `[Var]`
   is not accepted today. An argument of sort `[Expr]` would still
   need the comprehension.
2. **Exactly one `Spread` per fresh list.** Two patterns in separate
   scopes could bind the same list without harm. One is simpler to
   explain and to check. Is that enough?
3. **The names**: `fresh`, `Local`, `FreshNameScope`.


## 9. Implementation notes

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
- To verify: that the word `Spread` in a pattern reaches the plugin
  the same way on every supported GHC, and how a `Spread` inside
  arrow notation or under a pattern synonym should be treated, since
  the hygiene walk does not look inside those.
