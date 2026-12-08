# Haskell Macros: Specification

**Status:** draft, version 1. Nothing is implemented except a feasibility
spike (`spike/`). Statements marked **(verified)** were checked on
GHC 9.10.3 and 9.14.1, with the spike or by parsing test files; the
spike was also run on 9.12.2 and 9.12.4. Unless
it says otherwise, a "(verified)" on a piece of syntax means that it
parses; the expansion rules themselves have never been run. Section 15
lists what is still open.

The project is called *macrame*. Its core package is `macrame`, the
plugin module is `Macrame`, and companion packages are named
`macrame-aeson`, `macrame-openapi3` and so on (section 16).


## 1. Overview

A macro is a named rewrite rule over Haskell syntax. Macros are defined
in ordinary Haskell modules, in syntax the GHC parser already accepts,
and are expanded by a GHC source plugin right after parsing. The rest of
the compiler sees only the expanded module.

A macro is defined with `macro` and used with `expand`. Both are
followed by the name of the macro and then by its patterns or its
arguments:

```haskell
macro swap (a, b) = (b, a)

x = expand swap (1, 'c')
-- is compiled as
x = ('c', 1)
```

There are three kinds of macro, told apart by what they produce:

- An *expression macro*, like `swap`, produces an expression.

- A *declaration macro* produces a list of top-level declarations:

  ```haskell
  macro counter name = [d|
      newtype Name = Name Int deriving Show
      incName :: Name -> Name
      incName (Name n) = Name (n + 1)
    |]
    where
      Name    = capitalize name
      incName = "inc" ++ capitalize name

  expand counter clicks
  -- is compiled as
  newtype Clicks = Clicks Int deriving Show
  incClicks :: Clicks -> Clicks
  incClicks (Clicks n) = Clicks (n + 1)
  ```

- A *type macro* produces a type:

  ```haskell
  macro pair a = [t| (a, a) |]

  origin :: expand pair Int
  -- is compiled as
  origin :: (Int, Int)
  ```

In this document, expansions are shown with redundant parentheses
removed and with local variables under their original names; the real
expansion renames them (section 6).

A macro can do four things with its arguments:

- match them against the patterns of its clauses, which selects the
  clause that applies; an argument can carry [metadata](#metadata),
  and a clause can depend on its presence;
- copy them into the clause body;
- build new identifiers from them, with [name bindings](#7-name-bindings);
- repeat code once per element of a list argument, with
  [`each` and `spread`](#repetition).

A body can expand macros, including the one it belongs to, so a macro
can recurse over a list. An argument can be the expansion of another
macro, which is how the description of a type is shared between the
macros that generate code from it ([Descriptions](#descriptions)).

**Design constraints.** These follow from expanding at parse time and
shape everything below.

- *Expansion runs no user code.* It is pure term rewriting. A macro
  therefore needs no staging: it can be used in the module that defines
  it, before or after its definition.
- *Everything must parse as Haskell first.* Definitions and uses are
  valid Haskell syntax, so formatters and editors can read a module that
  uses macros. The price is that macros cannot introduce new syntax.
- *Operator fixities are unknown.* The parser leaves `a + b * c` as a
  flat chain; the renamer resolves it later. Macros cannot look inside
  operator expressions (section 5).
- *Names are unresolved.* The plugin runs before GHC knows what any
  name refers to. This is why every use of a macro is marked with
  `expand`: a macro name is never confused with a variable, a function
  or a type. It is also why a macro cannot ask what a name refers to;
  the names in generated code are resolved afterwards, each in the
  module where it was written (section 11).

**Non-goals.** Macros are deliberately weaker than Template Haskell:
no compile-time evaluation, no reification of types or instances, no
access to the typechecker.


## 2. Enabling

A module that defines or uses macros is compiled with the plugin, either
for a whole component (`ghc-options: -fplugin=Macrame`) or per file
(`{-# OPTIONS_GHC -fplugin=Macrame #-}`).

A module compiled without the plugin can import a module that defines
macros. It sees none of them.

In a module compiled with the plugin:

- **`macro` and `expand` are reserved.** Neither can be defined, bound
  as a variable, named in an import list, or given to a macro as its
  name (`ReservedName`). `macro` cannot be used as an ordinary name
  either (`ReservedName`). `expand` written where an expression or a
  type goes always starts a use, and is an error of its own if it is
  not applied to a name (`MalformedExpand`, section 4). A function called
  `expand` that another module exports can still be used under a
  qualifier, as `M.expand`.
- **A parse error hides all macro diagnostics.** If GHC's parser
  rejects the module, the plugin does nothing and GHC reports the parse
  error alone.
- **Quotations need their extension.** The bodies of declaration and
  type macros are written as `[d| … |]` and `[t| … |]`, so a module
  that defines one enables `TemplateHaskellQuotes`, with a `LANGUAGE`
  pragma or for its whole component. The plugin does not enable it,
  although it could: the extension changes the meaning of ordinary
  code (below), and a module should not be read differently without a
  pragma in the file or in its component to say so.
  A module that only uses macros needs nothing. If the extension is
  missing, GHC reports a parse error inside the body, such as "parse
  error on input ‘newtype’", with no hint of the cause
  **(verified)**; the plugin cannot improve the message, because it is
  not called when the parser fails outright **(verified)**. In a
  module where the extension is on, two pieces of ordinary code change
  meaning **(verified)**:
  - `[d|`, `[e|`, `[t|` and `[p|` start a quotation, so a list
    comprehension such as `[d|d <- ds]` must be written with a space,
    `[d | d <- ds]`;
  - `$x` and `$(…)`, with no space after the `$`, are read as splices
    and not as the operator `$`. Write `f $ x`.


## 3. Defining a macro

A macro is defined by one or more *clauses*. A clause is written as an
equation of `macro`:

```haskell
macro Name Pat1 … Patn = Body
macro Name Pat1 … Patn = Body
  where
    Binding1
    …
```

```haskell
macro allOf []       = True
macro allOf (g : gs) = g && expand allOf gs
```

Every top-level equation of `macro` is a macro definition and is
removed from the module. Clauses of different macros, with different
numbers of patterns, can follow each other directly **(verified: the
parser groups them into one binding and does not check arities)**.

### Clauses

- The name is an unqualified identifier, lowercase or uppercase
  (`MalformedMacroHead`). Lowercase is the convention.
- All clauses of a macro have the same number of patterns, its *arity*
  (`MacroArityMismatch`). The arity can be zero: `macro answer = 42`.
- All clauses of a macro have the same kind (`MixedMacroKinds`). The
  kind is determined by the body:

  | Body | Kind |
  |---|---|
  | Exactly a declaration quotation `[d\| … \|]` | Declaration macro |
  | Exactly a type quotation `[t\| … \|]` | Type macro |
  | Anything else | Expression macro |

- All clauses of a macro are in one module and form one contiguous
  block (`DiscontiguousMacroClauses`). There are no open macros. Two
  separate blocks of clauses with one name are this error too: the
  plugin cannot tell a macro that was split from a name that was used
  twice, so a module cannot define two macros with the same name.
- A clause has one unguarded body (`MalformedMacroBody`). There are no
  guards: a guard would run code. Distinguish cases with patterns.
- The `where` part of a clause can only contain
  [name bindings](#7-name-bindings).
- Macros have their own namespace: a macro can have
  the name of a function, a variable or a type, since a name is looked
  up as a macro only where it follows `expand`.
- A variable bound in the head and used nowhere in its clause, neither
  in the body, the qualifiers of its loops included, nor in the `where`
  part, is a warning (`UnusedMacroParameter`), unless its name starts
  with `_`.

### Bodies

- The body of an expression macro is any Haskell expression. It need
  not be a meaningful expression by itself: a
  [description](#descriptions) is an expression macro whose body is
  only ever taken apart by other macros.
- The body of a declaration macro is a declaration quotation. It can
  contain anything a `[d| … |]` quotation can: data, newtype, type,
  class and instance declarations, signatures, bindings, fixity
  declarations, and [nested uses](#9-declaration-macros). `[d| |]` is
  allowed and expands to no declarations; it is the usual base case of
  a recursive declaration macro.
- The body of a type macro is a type quotation. It can contain any
  type.

A Template Haskell quotation is allowed only as the whole body of a
declaration or type macro. Any other quotation in a body is an error
(`QuotationInMacro`): `[| … |]`, `[e| … |]`, `[p| … |]`, and a
`[d| … |]` or `[t| … |]` that is only a part of the body. So is a
quotation in an argument of an `expand`.

A body is read with the language extensions of the module that defines
the macro. For example, a `forall` in a body needs `ExplicitForAll`, or
an extension that implies it, in that module **(verified: without it
the parser rejects the body)**.

**When errors are reported.** An error that can be decided from a
definition alone is reported when the defining module is compiled, even
if the macro is never used. Examples: a malformed head, body or `where`
part; an `expand` in a body that names an unknown macro, a known one
with the wrong number of arguments, or one whose kind does not fit a
declaration line (section 4); an `each` or a `spread` in a form
or a position that section 7 does not allow. An error that depends on the arguments is reported at
the use.


## 4. Expanding a macro

A macro is used with `expand`:

```haskell
expand Name Arg1 … Argn
```

```haskell
expand swap (a, b)
expand Lib.swap (a, b)
expand answer               -- arity 0
```

- `Name` is the name of a macro, optionally qualified
  (`UnknownMacro` if no such macro is visible).
- The number of arguments is exactly the arity of the macro
  (`WrongNumberOfArguments`). To apply the result of an expansion to
  something, parenthesise the use: `(expand pick (f, g)) x`.
- `expand` must be applied to a name. Anything else is
  `MalformedExpand`: `expand` alone, in backticks, in an operator
  section, or followed by something that is not a name. This covers
  every `expand` written where an expression or a type goes, such as
  `map expand xs`. `ReservedName` (section 2) is for the places where a
  name is introduced.

**(Verified:** the form parses in expressions, as a top-level line and
in types, with unqualified and qualified names.**)**

### Where each kind can be used

| Kind | `expand` can appear |
|---|---|
| Expression macro, type macro | wherever an expression or a type can |
| Declaration macro | as a top-level line of a module, or as a line of a declaration macro's body |

**Expression and type macros are judged where their result lands.**
Either kind can be expanded where an expression is written and where a
type is written, in a body and in the code of a module. An `expand`
stands for a term, and what that term must be is decided where it
finally lands in the result of the outermost use (section 6), not
where the `expand` is written. The kind of such a macro decides two
things only: how its body is written (section 3), and how its
expansion is marked. The expansion of a type macro is a term written as
a type; the expansion of an expression macro is whatever its body
builds.

- The expansion of a type macro that lands in an expression position
  is an error (`TypeInExpression`): `y = expand pair Int`.
- The expansion of an expression macro that lands in a type position
  must read as a type (`ArgumentNotAType`). With
  `macro typeOf (_ :: t) = t`, the signature
  `x :: expand typeOf (userAge :: Int)` is `x :: Int`.
- An expansion that does not land at all is not checked. Inside the
  arguments of an `expand`, as the list of a generator or as the
  operand of a `spread` (section 7), it is a term for a macro to
  inspect or to take elements from. So a description, which is an
  expression macro, can be used from a signature,
  `x :: expand fieldTypeOf (expand user) userAge`, and
  `Con { spread :: expand recordFields fields }` expands an expression
  macro where a type is written.
- A body can expand a macro of the other kind. An expression macro can
  build a list of types with a type macro:

  ```haskell
  macro fieldTypes fields = each [ expand fieldType f | f <- fields ]
  ```

  and a type macro can end in an expression macro:
  `macro annotationOf f = [t| expand typeOf f |]`.

**Declaration macros are judged where they are written.** A
declaration macro expanded anywhere but in a declaration line is an
error, and so is an expression or type macro expanded as a declaration
line (`MacroKindMismatch`). A declaration macro can never be expanded
in an argument. The error is reported when the macro is defined if the
name is written in a body, and at the use if the name comes from a
variable (below).

Uses are recognised in the source of the module and in code that
another macro generated. They do not depend on order: a module can use
a macro it defines further down. An `expand` in code that a Template
Haskell splice generates is not recognised, since splices run after
the plugin. An `expand` inside a quotation in ordinary code, as in
`[| expand swap (1, 2) |]`, is expanded like any other use.

A use is recognised at every expression and every type of the parsed
module, however deeply it is nested. Besides the usual places, that
includes:

- a type inside a pattern: `\(x :: expand pair Int) -> …`;
- the expression of a view pattern:
  `f (expand getter size -> n) = …`;
- the expression of a Template Haskell splice written in the module:
  `$(mk (expand swap (1, 2)))`;
- `deriving` clauses, `via` types, kind signatures and type
  applications;
- the type of a `SPECIALISE` pragma and the expression of an `ANN`
  pragma.

A use in the place of a pattern itself is not recognised: there are no
pattern macros (section 13). Nor is one in the text of a quasi-quote,
which the parser keeps as a string. None of this has been tried
(section 15.2).

### Order of expansion

An *outermost use* is an `expand` written in the code of a module,
outside its macro clauses, that is not inside the arguments of another
`expand`. Expanding an
outermost use, with everything it leads to, is one unit of work: the
limits of section 12 are counted per outermost use, and its result is
turned back into Haskell syntax only when it is complete.

Arguments are expanded first. To expand `expand m a1 … an`:

1. Expand every `expand` inside the arguments `a1 … an`, innermost
   first.
2. Select the first clause of `m` whose head matches the resulting
   arguments ([Patterns and matching](#5-patterns-and-matching)). If
   none matches, the use is an error (`NoMatchingMacroClause`).
3. Build the expansion from the clause
   ([Bodies and substitution](#6-bodies-and-substitution)).
4. Replace the use with the expansion.
5. Expand every `expand` in the expansion, by the same steps.

Consequences:

- **A macro sees its arguments already expanded.** It never receives
  an unexpanded use. In `expand record (expand user)`, `record` is
  given the expansion of `user`.
- **An argument is expanded once**, however often the macro copies it,
  and even if the macro discards it. An error in an argument is
  reported even when the selected clause ignores that argument.
- **The `expand`s of a body are expanded after the clause is
  selected.** A recursive macro therefore stops at its base case:

  ```haskell
  macro allOf []       = True
  macro allOf (g : gs) = g && expand allOf gs

  ok = expand allOf [p, q]     -- ok = p && (q && True)
  ```

- To expand something only in some cases, write the `expand` in the
  bodies of the clauses concerned, not in an argument.

These steps work on *terms*: pieces of syntax that may mix what Haskell
keeps apart, such as a type macro's argument that is a whole field with
its metadata. A term has to be valid Haskell only where it ends up in
the result of an outermost use.

### Macro names

The name after `expand` is looked up among macros only.

- **A name is resolved in the module where it is written.** A name
  written in a module's own code is resolved with that module's
  imports. A name written in a macro body is resolved in the module
  that defines the macro, when that module is compiled. A body can
  therefore expand helper macros that its module does not export, and
  the user of a macro never has to import its helpers.
- **A macro variable can stand for the name.** In a body, the name
  after `expand` can be a head variable or a loop variable. Its
  argument must then be an identifier, optionally qualified
  (`ArgumentNotAName`), which is resolved in the module where it was
  written:

  ```haskell
  macro applyTo x k = expand k x

  y = expand applyTo (1, 2) swap     -- y = (2, 1)
  ```

  This is how a macro is passed to another macro: by name. A variable
  of the clause takes precedence over a visible macro with the same
  spelling.
- **A computed name is written by the macro.** The name after `expand`
  can also be a [placeholder](#7-name-bindings). Its value is text that
  the macro built, so it is resolved in the module that defines the
  macro, even if the text came from an argument. A built name keeps
  that module when it is passed to another macro and used there after
  `expand`. A fresh name made by the hygiene rule (section 6) is never
  the name of a macro (`UnknownMacro`). To expand a macro that
  was passed in, use the variable itself, as `applyTo` does, or an
  alias of it (section 7), and not a placeholder computed from it.
- The visible macros of a module are the ones it defines, exported or
  not, and the ones it imports
  ([Export and import](#export-and-import)).


## 5. Patterns and matching

The head of a clause is a list of patterns. A use supplies a list of
arguments. Matching compares each pattern with the corresponding
argument as a piece of syntax: after the `expand`s inside it have been
expanded (section 4), the argument is not evaluated, simplified or
resolved in any way.

Arguments are usually written as expressions, and this section
describes them that way. The arguments of a use written in a type,
such as a signature, are written as types;
[section 10](#arguments-written-as-types) says how the same patterns
apply to them.

Parentheses around a term are ignored on both sides: `(x)` and `x` are
the same term, and so are `f (x)` and `f x`. There is one exception:
parentheses around an application that is itself applied are kept, so
`(C a) b` is not the same term as `C a b`.

| Pattern | Matches |
|---|---|
| `x` | Any argument. Binds `x` to it. |
| `_` | Any argument. Binds nothing. |
| `x@p` | An argument that `p` matches. Binds `x` to the whole argument. |
| A literal: `1`, `-1`, `2.5`, `'c'`, `"s"` | The same literal, compared as it is written: `0x10` does not match `16`, and `1.0` does not match `1`. |
| `C p1 … pn`, `C` | An application of the constructor `C`, written the same way, to exactly `n` arguments, each matching. |
| `(p1, …, pn)`, `()` | A tuple expression of the same size, each component matching. Tuple sections do not match. |
| `(p :: t)` | An argument with a type annotation, `e :: T`: `p` matches `e`, and `t` is bound to the type `T`. `t` is a lowercase type variable or `_`. |
| `[p1, …, pn]`, `[]` | A list of exactly `n` elements, each matching. |
| `p : ps` | A non-empty list: `p` matches the first element, `ps` the rest. |
| `p :@ q` | An argument that `p` matches and that carries a piece of metadata that `q` matches. See [Metadata](#metadata). |

Rules:

- **Lists.** A list literal `[e1, …, en]` and a chain `e1 : … : en : []`
  are the same term. A pattern `[a, b]` matches the argument `x : [y]`,
  and `(g : gs)` matches `[p, q, r]`, binding `gs` to `[q, r]`.
  A string literal is not a list.
- **Applications.** `C a b` is the application of `C` to two arguments.
  `(C a) b` is a different term, the application of `(C a)` to `b`, and
  is not matched by the pattern `C x y`. The constructor of a pattern
  `C x y` must be written bare in the argument: `(C :@ Tag) a b` does
  not match it.
- **Operator chains.** The parser gives the plugin a chain of operators
  without its grouping. The plugin groups a chain itself in two cases
  only, in patterns and in arguments:
  - every operator in it is `:`, which associates to the right:
    `a : b : cs` means `a : (b : cs)`;
  - every operator in it is `:@`, which associates to the left
    ([Metadata](#metadata)).

  Every other operator expression is *opaque*: it is matched only by a
  variable, `_`, or an as-pattern over them. That includes a chain that
  mixes `:` with another operator, such as `p && q : rest`, since the
  plugin cannot know how it groups; write `(a + b) : c` to have a cons.
  (A chain that mixes `:@` with another operator is not opaque but an
  error: see [Metadata](#metadata).)
  `1 + 1` does not match the pattern `2`, and no pattern can take
  `a + b` apart. Operators other than `:` and `:@` are not allowed in a
  head (`MalformedMacroHead`).
- **Names are compared as written.** A pattern `Just x` does not match
  the argument `Data.Maybe.Just 1`, and the other way round. What a
  name refers to plays no part in matching (section 11).
- **Repeated variables.** A variable that occurs twice in one head
  matches only arguments that are identical terms: the same syntax, up
  to source locations and ignored parentheses. Two literals are
  identical if they are written the same way, as for a literal
  pattern. Two identifiers are
  identical if they have the same spelling and were written in the same
  module. A name built by a name binding counts as written in the
  module that defines the macro that built it; an alias (section 7) is
  the identifier it stands for. A fresh name made by the
  hygiene rule is identical only to itself. Whether a term was written
  as a type or as an expression (section 6) does not count: by the
  correspondence of section 10, `Int` taken from an annotation
  `v :: Int` is identical to `Int` passed as an expression. Opaque
  terms are identical only to the same syntax of the same sort.
- **Use-site variables.** A variable at the use site is just an
  identifier. It is matched only by a variable pattern, by `_`, by an
  as-pattern over them, or, if it carries metadata, by a `:@` pattern
  over them.
- **Typed arguments.** `e :: T` is the way to pass a type next to a
  name: `[userName :: Text, userAge :: Int]` is a list of two such
  arguments. The type is parsed as a type, so every type the using
  module's extensions allow can be written, function types included
  **(verified)**. The `t` of `(p :: t)` is bound to a term written as a
  type; section 6 says where such a term can be used.
- Other pattern forms (records, bang and lazy patterns, view patterns,
  or-patterns) are not allowed in a head (`MalformedMacroHead`).

### Metadata

Any argument, or any part of one, can be decorated with *metadata*,
using the operator `:@`:

```haskell
macro user = Record User [userName :: Text, userAge :@ Optional :: Int]
```

Metadata is information for macros only. It lets the author of a
description say things that one consumer cares about and the others
can ignore.

```haskell
macro parser (f :@ Optional :: _) = optionalField f
macro parser (f :: _)             = requiredField f
```

**Syntax.** `e :@ m1 :@ … :@ mn` is the term `e` with the metadata
`m1`, …, `mn`. Each `mi` is an expression, typically a constructor-like
tag, alone or applied to values: `Optional`, `Key "age"`,
`Default (-1)`. The tags are not declared anywhere; like the shape of a
description, they are a convention between the macros that use them.

- `:@` is resolved by the plugin, like `:`. It associates to the left:
  `e :@ a :@ b` gives `e` two pieces of metadata, in that order.
  Application binds tighter, so `e :@ Default 0` carries `Default 0`.
- A chain that mixes `:@` with any other operator, `:` included, is an
  error (`MalformedMetadata`), wherever it occurs: in a head, in a
  body or in an argument. Use parentheses: `(a + b) :@ Tag`, `(x :@ Tag) : xs`. Inside a
  list literal none are needed: `[x :@ Tag, y]`.
- `:@` and a type annotation combine in two ways. `f :@ Optional :: T`
  puts the metadata on `f`; `(f :: T) :@ Optional` puts it on the
  annotated term. They are different terms, and a pattern that asks
  for `Optional` in one place does not find it in the other. This
  document always writes the first form.
- The same syntax is used in patterns and in arguments
  **(verified)**.
- Inside the arguments of an `expand`, and in macro bodies, `:@` always
  means metadata. A real operator `:@` cannot be used there, since its
  applications would be erased. A module compiled with the plugin gets
  a warning (`MetadataOperatorInScope`) if it defines an operator `:@`,
  or imports a module that exports one without hiding it. A module
  that needs such an import and uses the operator only outside macros
  can switch the warning off (section 12).

**Matching.**

- *A pattern `p :@ q1 :@ … :@ qn`* matches a term if `p` matches the
  term, and every `qi` matches one of the term's pieces of metadata.
  The order of the metadata does not matter, and the term may carry
  more than the pattern asks for. Each `qi` is matched on its own
  against the pieces in source order and takes the first one it
  matches; two `qi` can take the same piece, and no other piece is
  tried if a later part of the head then fails. A `qi` is a pattern, so
  it can bind variables: `f :@ Default d` binds `d`. A `qi` cannot be a
  bare variable or `_` (`MalformedMacroHead`).
- *Metadata is transparent.* A pattern that does not mention `:@`
  matches a term whatever metadata it carries: the pattern `(x, y)`
  matches `(1, 2) :@ Tag`, and a list pattern matches a decorated list,
  as a generator accepts one (section 7). The metadata of a list belongs to
  that list and not to its parts: `(g : gs)` matched against
  `[a, b] :@ Tag` binds `gs` to `[b]`. A consumer that knows nothing
  about a tag therefore keeps working when a description starts using
  it.
- *Absence is expressed by clause order.* There is no pattern for "does
  not carry `Optional`". Put the clause that asks for it first; the
  clauses after it handle the rest, as in `parser` above.
- *A variable keeps the metadata.* A variable, or the name of an
  as-pattern, is bound to the whole term with all its metadata. That
  includes the pieces a `:@` pattern asked for: in `(x :@ A)` matched
  against `v :@ A :@ B`, `x` is bound to `v :@ A :@ B`. Passing a
  variable on to another macro passes the metadata on.
- Two terms with different metadata, or with the same metadata in a
  different order, are not identical terms for a repeated variable.

**Erasure.** Metadata never reaches GHC. When the expansion of an
[outermost use](#order-of-expansion) is complete, every `:@` in the
generated code is replaced by the term it decorates: an argument
`userAge :@ Optional` that was copied into an expression is compiled as
`userAge`. Erasure happens only then, and not when an inner use such as
the `expand user` of `expand record (expand user)` is expanded, so that
metadata survives while an expansion is passed from one macro to
another. Erasure comes before the checks on where a term lands
(section 6): a position sees the term without its metadata, so
`Maybe (Int :@ Tag)` in a type position is the type `Maybe Int`.


## 6. Bodies and substitution

The expansion of a use is built from the body of the selected clause:

1. Rename the local binders of the body
   ([Hygiene](#hygiene-of-local-binders)). This is done on the body as
   it was written, before anything from an argument enters it, so the
   renaming can never touch a name that came from the use.
2. Evaluate the [name bindings](#7-name-bindings) of the clause's
   `where` part.
3. Fill the body in. Each head variable is replaced with the argument
   it was bound to and each name placeholder with its name; the loops
   are run, each copy receiving its element and the values of the
   loop's own `let` bindings, which are evaluated for that element; and
   the spreads are applied ([Repetition](#repetition)). An `expand` whose expansion is
   needed for this, as the list of a generator or the operand of a
   `spread`, is expanded as soon as its own arguments are filled in.

A local binder that the body passes to another macro, as `o` in
`\o -> expand parseField ty o f`, is passed under its fresh name.

### Positions

A head variable can occur in several kinds of position in a body. The
position decides what its argument must be.

| Position in the body | The argument must be | Otherwise |
|---|---|---|
| Expression | Any expression. | — |
| Argument of an `expand` | Any term. | — |
| Name: a binder (`name = …`, `name :: …`, `\name -> …`), a pattern variable, a record field label, a variable in backticks, a type variable where it is bound (`data Box a`, `class C a`, `forall a.`) | An unqualified lowercase identifier. | `ArgumentNotAName` |
| The name after `expand` | An identifier, optionally qualified. | `ArgumentNotAName` |
| Type (`… :: ty`, a field type, an instance head) | A term that reads as a type (below). | `ArgumentNotAType` |

```haskell
macro def name ty val = [d|
    name :: ty
    name = val
  |]

expand def limit Int (2 * 21)
-- is compiled as
limit :: Int
limit = 2 * 21
```

An argument in a name position must be an identifier that could be
written there. An operator such as `(+)` is not accepted, nor is an
uppercase identifier where a variable is defined, nor a name that the
hygiene rule made fresh. A fresh name is not accepted in a name
expression either (section 7).

**Terms that read as types.** A term is written either as a type or as
an expression, and remembers which:

- *Written as a type:* the `T` of an annotation `e :: T`, whether an
  argument or a body wrote it, an argument given in type syntax
  (section 10), and the expansion of a type macro. Such a term is
  accepted in a type position as it is, whatever type it is. Every
  part of it is written as a type too: a part that a pattern takes out
  keeps the mark, a literal included.
- *Written as an expression:* every other term. It is converted to
  a type if it is built only from identifiers (uppercase: a type
  constructor; lowercase: a type variable), applications, tuples,
  lists, unit, parentheses, and string, character and non-negative
  integer literals: `Int`, `Maybe a`, `[(Int, String)]`, `Map k [v]`,
  `Proxy "name"`. Parts of it that were written as types are kept as
  they are. Anything else is rejected, on every compiler, including a
  function type `a -> b` written as an expression. (`a -> b` is not an
  expression at all in GHC 9.10; GHC 9.14 parses it **(verified)**, but
  the plugin does not accept it.) To pass an arbitrary type, use a
  typed argument, `e :: a -> b`, which a `(p :: t)` pattern takes apart
  (section 5).

**A list lands in a type as brackets.** A list term in a type position
is written out as `[e1, …, en]`, whether it was a literal or a `:`
chain, and GHC reads the brackets as it reads them in source: `[a]` is
the list type, `[]` is the list constructor, and `[a, b]` is a
type-level list. The plugin never adds a promotion tick, and a term
does not remember what its list once meant. So when a macro takes the
type-level list `[a, b]` apart with `(x : xs)`, the remainder `[b]`
lands as the list type. To land a list term as a type-level list
whatever its length, spread it into a list written with a tick,
`'[spread xs]` (section 7).

**When a position is checked.** Name positions and name expressions
are checked when the argument is substituted, because the name is
needed at once. Expression and type positions are checked only when the
[outermost use](#order-of-expansion) is complete and its result is
turned back into Haskell. What counts is where a term lands in that
result, not which bodies it passed through on the way. The error is
reported at the outermost use, with the expansion chain and the
location of the term.

**Types do not become expressions.** A term written as a type cannot
land in an expression position of the result (`TypeInExpression`). It
can pass through any number of macros, as an argument of an `expand` or
through the body of an expression macro, and it can be used in a name
position or a name expression if it is a plain identifier. An
expression macro can therefore pick a type out of a term:

```haskell
macro typeOf (_ :: t) = t

x :: expand pair (expand typeOf (userAge :: Int))    -- x :: (Int, Int)
```

The same use written where an expression is expected, as in
`y = expand typeOf (userAge :: Int)`, is an error: there the type lands
in an expression.

A variable in a type position of a body is written in lowercase, like a
type variable, and is replaced by the whole type. A head variable
cannot be written where Haskell requires an uppercase identifier, such
as the name in `data Name = …`. Use a
[name placeholder](#7-name-bindings) there.

**Metadata is ignored in name and type positions.** Where a body uses
a variable as a name, as the name after `expand` or as a type, or in a
name expression (section 7), the metadata of its argument is dropped: `capitalize f` and `f = …`
work the same whether or not `f`'s argument was decorated. The same
holds for what `spread` puts into a declaration (section 7): the
element `userAge :@ Optional :: Maybe Int` is the field `userAge`.

**Substitution never descends into an argument.** A head variable or a
placeholder that happens to occur inside an argument is left alone. The
same goes for the words `each` and `spread` (section 7): they are
constructs only where a clause writes them. In an argument that came
from ordinary code they are ordinary names, and stay so after the
argument is copied into a body.

**Names stored as text are not substituted.** Substitution works on
identifiers. In `r.field` (record dot syntax) and `#field` (a label),
GHC stores the name as a piece of text, and a head variable or
placeholder written there is not replaced. Use `field r`.

Everywhere else, substitution reaches every identifier of a body. That
includes the names in pragmas, such as `{-# INLINE name #-}` and
`{-# SPECIALISE name :: ty #-}` in a declaration body, where `name`
can be a head variable or a placeholder. Free text is not reached: the
message of a `DEPRECATED` or `WARNING` pragma, and the content of a
quasi-quote.

### Parentheses

Every substituted argument and every expansion is treated as a single
term, as if it were parenthesised. Fixity resolution, which runs after
expansion, can never regroup the inside of an argument with the
operators around it:

```haskell
macro double x = x * 2

y = expand double (a + 1)     -- y = (a + 1) * 2
```

### Hygiene of local binders

A *local binder* of a body is a variable that the body binds inside an
expression or a function definition: a lambda or function parameter, a
variable of a `case` alternative, a `do` or comprehension binding, a
name defined by a `let` or by the `where` block of a function.

The following are never local binders:

- head variables, name placeholders and loop variables;
- the names a declaration body defines at its top level, and the
  methods defined in its class and instance bodies. Defining them is
  the purpose of the macro;
- record fields.

Each local binder is renamed to a fresh name, which cannot be written
in source code, together with the occurrences that refer to it. Fresh
names start with an underscore ([Warnings](#warnings)).
Renaming follows Haskell's scoping rules, which depend only on the
syntax of the body. An occurrence of the same spelling outside the
binder's scope is a different name and is left alone.

```haskell
macro twice x = let y = x in y + y

z = expand twice (y + 1)    -- the body's y cannot capture the user's y
```

```haskell
macro mk = [d|
    data T = T { name :: String }
    mkT name = T { name = name }
  |]
-- the parameter `name` and its use on the right of `=` are renamed;
-- the field `name` is not
```

- A record pun (`T { name }`) stands for `T { name = name }` and is
  treated that way.
- A record wildcard (`T {..}`) binds variables the plugin cannot see.
  They are not renamed, so a body that uses a wildcard gets no
  protection for those variables.
- Type variables are not renamed in this version.

This rule protects the user's variables from the macro's binders. The
macro's own names are protected from the user's scope by another rule:
they are resolved where the macro is defined
([Names and modules](#11-names-and-modules)).


## 7. Name bindings

Haskell has no syntax for an identifier made of parts. A clause
declares such identifiers in its `where` part, as *name bindings*:

```haskell
macro accessors name field = [d|
    getField :: Name -> Int
    getField = field
    setField :: Int -> Name -> Name
    setField v r = r { field = v }
  |]
  where
    Name     = capitalize name
    getField = "get" ++ capitalize field
    setField = "set" ++ capitalize field
```

A name binding has the form `Placeholder = NameExpr`.

- The *placeholder* is an identifier, uppercase or lowercase. In the
  body it stands for the computed name wherever it occurs as an
  identifier: as a variable, a binder, a field, a data constructor, a
  type constructor, a class, or the name after `expand`. An uppercase
  placeholder such as `Name` can be used as a type constructor and as a
  data constructor in the same body, as in `newtype Name = Name Int`.
- A *name expression* is built from:

  | Form | Value |
  |---|---|
  | `"text"` | The text. |
  | `x`, a head variable or a loop variable | The identifier it is bound to. The argument must be an unqualified identifier or a string literal (`ArgumentNotAName`). A name that the hygiene rule made fresh is not accepted (section 6). A binding that consists of this form alone is an alias, with rules of its own (below). |
  | `p`, another placeholder in scope | Its value. In the `where` part, the placeholders in scope are the others of the same `where`. In a `let` of a loop, they are those of the `where` part and of the `let` qualifiers before it. Bindings cannot be cyclic. |
  | `e1 ++ e2` | Concatenation. |
  | `capitalize e` | `e` with its first character in uppercase. |
  | `uncapitalize e` | `e` with its first character in lowercase. |
  | `dropPrefix p e` | `e` without its prefix `p`. `e` must start with `p` (`NamePrefixMismatch`). |
  | `(e)` | `e`. |

  Nothing else is allowed (`MalformedNameBinding`). `capitalize`,
  `uncapitalize`, `dropPrefix` and `++` are not Haskell functions here:
  they are the whole language of name expressions, and no import is
  needed. `dropPrefix` fails when the prefix is absent, so that a
  misspelled prefix cannot pass unnoticed:
  `uncapitalize (dropPrefix "user" field)` turns `userName` into `name`
  and rejects `accountId`. `capitalize` and `uncapitalize` leave empty
  text empty, and leave unchanged a first character that has no other
  case, such as `_` or a digit. Neither is an error by itself; the
  result is checked where it is used as an identifier (below).
- The value of a name expression is a piece of text. It is checked only
  where the placeholder is used as an identifier in the body: there it
  must be a valid Haskell identifier, not a reserved word, and of the
  same class as the placeholder, uppercase for an uppercase placeholder
  and lowercase for a lowercase one (`MalformedMacroName`). `macro` and
  `expand` count as reserved words here: the name lands in a module
  where both are reserved (section 2). `each` and `spread` do not: they
  are constructs only where a clause writes them (section 6), so a
  built `each` is an ordinary identifier. A
  placeholder used only inside other bindings can hold any text, such
  as `type`. The placeholder's own spelling is otherwise irrelevant; it
  never appears in the expansion.
- A placeholder cannot have the name of a head variable, of a loop
  variable in scope or of another placeholder of its clause
  (`MalformedNameBinding`). A placeholder or a loop variable used
  nowhere in its clause, neither in the body, the qualifiers of its
  loops included, nor in another binding, is a warning
  (`UnusedMacroParameter`), unless its name starts with `_`.
- Name bindings are evaluated at each expansion, after the clause is
  selected. A built name is an ordinary identifier. Where it is used as
  a variable, a constructor or a type, it is resolved in the using
  module (section 11). Where it follows `expand`, it is resolved in the
  module that defines the macro.
- **A binding that is a single variable is an alias.** `Con = ty`
  builds nothing: `Con` stands for the identifier that `ty` is bound
  to, with the module where that identifier was written and what it
  was resolved to there (section 11). An alias exists to put a name
  where Haskell requires an uppercase word, as in `Con { … }` or in a
  constructor pattern, without changing what the name means. After
  `expand`, an alias is resolved like the variable itself (section 4).
  Any binding that computes builds a name, even `capitalize ty` when
  the text comes out unchanged, and so does a binding to a variable
  whose argument is a string literal. Three details:
  - The identifier can be qualified. `Con = ty` with `ty` bound to
    `M.User` stands for `M.User`, which is then accepted or rejected by
    the position where the alias is used: a reference accepts it, a
    binding position does not (`ArgumentNotAName`).
  - The identifier must have the class of the placeholder, uppercase
    for an uppercase placeholder and lowercase for a lowercase one
    (`MalformedMacroName`), as for a built name.
  - A binding to another placeholder, `P = q`, makes `P` an alias if
    `q` is an alias, and a built name if `q` is a built name.

**String bindings.** A binding of the form `placeholder = show NameExpr`
makes a *string placeholder*. In the body it stands for a string
literal holding the computed text, not for an identifier. The
placeholder is lowercase and is used in expression and pattern
positions. The text need not be a valid identifier.

```haskell
macro labelled field = (label, field)
  where label = show (dropPrefix "user" field)

d = expand labelled userName    -- d = ("Name", userName)
```

`show` is allowed only at the top of a binding. A string placeholder
cannot be uppercase, cannot be used in another name expression, and
cannot be written where an identifier is required: in a signature, as
the name of a function equation, as a field label, in a type, or after
`expand`. Each of these is `MalformedNameBinding`, reported when the
macro is defined.

Name bindings work the same way in every kind of macro:

```haskell
macro getter field = getField
  where getField = "get" ++ capitalize field

n = (expand getter size) config     -- n = getSize config
```

### Repetition

A list is turned into repeated code by two constructs, both written in
the body. `each` loops over a list. `spread` puts the elements of a
list into a sequence. Each is ordinary Haskell syntax with one word in
front: without the word, what is left is a comprehension, an equation,
an alternative or an argument. **(Verified: every form shown in this
subsection parses.)**

`each` and `spread`, and their capitalised forms `Each` and `Spread`,
have this meaning only in macro clauses. There the four words cannot be
used unqualified for anything else: not as an ordinary name, not as
a head variable, a loop variable, a placeholder or a tag, and not as
the name of a macro, in the head of a clause or after `expand`
(`ReservedName`). A qualified name such as `L.each` is an ordinary
name. Outside macro clauses the four words are ordinary names.

#### Loops

| Where | Form | Produces |
|---|---|---|
| An expression | `each [ e \| quals ]` | A list with one `e` per element. |
| A function equation | `each f p1 … pn \| quals = e` | One equation `f p1 … pn = e` per element. |
| A case alternative | `Each pat \| quals -> e` | One alternative `pat -> e` per element. |
| A line of a declaration body | `each [ f :: ty \| quals ]` | One signature `f :: ty` per element. |

```haskell
macro enum ty cons = [d|
    data T = Spread cons
      deriving (Show, Eq, Enum, Bounded)

    describe :: T -> String
    each describe Con
      | c <- cons
      , let Con = c
      , let label = show c
      = label
  |]
  where
    T = ty

expand enum Color [Red, Green, Blue]
-- is compiled as
data Color = Red | Green | Blue deriving (Show, Eq, Enum, Bounded)

describe :: Color -> String
describe Red = "Red"
describe Green = "Green"
describe Blue = "Blue"
```

**Qualifiers.** What follows the `|` is a list of qualifiers, separated
by commas. A qualifier is one of:

- a *generator*, `Pat <- xs`;
- a *name binding*, `let Placeholder = NameExpr`.

Nothing else is allowed (`MalformedEach`). There is no boolean
condition, since no code runs, and an ordinary guard cannot stand next
to a loop.

**Generators.**

- `xs` is any expression of the body that is a list term once it is
  filled in: a head variable, a variable of an earlier generator, a
  list written out, with or without a `spread` among its elements, a
  `:` chain, an `expand`, or another `each [ … ]`. An `expand` is
  expanded first, like an argument (section 4). The resulting term must
  be a list literal or a `:` chain ending in `[]`
  (`ArgumentNotAList`). A placeholder is a name and not a list, and is
  rejected in the same way. Metadata on the list is ignored.
- `Pat` is a pattern, as in a head (section 5). It is matched against
  each element in turn. A pattern form that a head does not allow,
  such as a bang pattern, is `MalformedEach`.
- **An element that does not match is an error**
  (`NoMatchingElement`). A Haskell comprehension would skip it; a loop
  never does, so that a malformed description is reported and not
  silently shortened. To leave elements out, filter the list first with
  a recursive macro, where the order of the clauses can also express
  what an element lacks:

  ```haskell
  macro visible []                        = []
  macro visible ((_ :@ Hidden :: _) : fs) = expand visible fs
  macro visible (f : fs)                  = f : expand visible fs
  ```

- The variables of `Pat` are the *loop variables*. They are in scope in
  the qualifiers that follow and in the repeated code, and are
  substituted like head variables (section 6). An uppercase identifier
  in `Pat` is a constructor pattern, as in a head; to use an element as
  an uppercase name, bind it to a variable and add a name binding, like
  `let Con = c` above.
- Several generators nest, as in Haskell: a later one runs once per
  element of an earlier one, and can loop over one of its variables.

**Name bindings in a loop.** A `let` qualifier holds name bindings, in
the forms of this section, string bindings included. They can use the
loop variables and the placeholders in scope, those of the `where`
part and of earlier `let` qualifiers, take one value per element, and are in scope in the
qualifiers that follow and in the repeated code. A binding that does
not depend on a loop belongs in the `where` part of the clause.

A loop variable, or a placeholder bound in a loop, cannot have the name
of a head variable, of a placeholder of the `where` part, or of a loop
variable or placeholder of another generator or `let` that is in scope,
in the same loop or in an enclosing one (`MalformedNameBinding`).
Within the pattern of one generator a variable can occur twice, with
the meaning it has in a head (section 5).

**The four forms.**

- *Comprehension.* `each [ e | … ]` can be written wherever a body has
  an expression, including inside the arguments of an `expand` and as
  the argument of `spread`. Its value is a list term: it can be
  matched, passed on, or looped over, like any other list. It cannot be
  written in a type, where Haskell has no comprehensions.
- *Equation.* `each f p1 … pn | … = e` can be written wherever Haskell
  allows an equation: at the top level of a declaration body, in a
  class or instance body, in a `let` or `where` block. The function is
  written in prefix form. It can have no patterns at all:
  `each name | … = e` defines one value per element. `f` can be a
  placeholder bound in the loop, so that each element defines a
  different function; their signatures are repeated by the signature
  form below. The copies take
  the place of the `each` equation, in order. Equations with the same
  name next to them are joined with them (section 9), so a fixed
  equation, such as a fallback, can follow. A `where` block attached
  to the equation is copied with each copy. The equation has one
  right-hand side: several guarded alternatives are `MalformedEach`,
  here and in the alternative form below.
- *Alternative.* `Each pat | … -> e` can be written in `case` and
  `\case`. The word is capitalised because only a constructor parses in
  front of a pattern. After `Each` comes the pattern, as it would be
  written without it: `Each Con a b`, `Each w@(Con a)`,
  `Each (a : as)`. `Each` must be the outermost word of the pattern:
  `Each a : as`, which Haskell reads as `(Each a) : as`, is rejected
  (`MalformedEach`).
- *Signature.* `each [ f :: ty | … ]`, written as a line of its own at
  the top level of a declaration body, produces one signature
  `f :: ty` per element. The signatures take the place of the line, in
  order. The element must be one name with a type (`MalformedEach`):
  `f` is in a name position and `ty` in a type position (section 6).
  `f` is usually a placeholder bound in the loop. This form is the
  companion of an equation whose name changes with each element:

  ```haskell
  macro getters (Record ty fields) = [d|
      each [ getField :: ty -> expand fieldType f
           | f@(field :: _) <- fields
           , let getField = "get" ++ capitalize field ]
      each getField r
        | (field :: _) <- fields
        , let getField = "get" ++ capitalize field
        = field r
    |]

  expand getters (expand user)
  -- is compiled as
  getUserName :: User -> Text
  getUserAge :: User -> Maybe Int
  getUserName r = userName r
  getUserAge r = userAge r
  ```

  The description `user` and the type macro `fieldType` are those of
  the worked example in section 9, where `userAge` is tagged
  `Optional`. A signature need not stand next to its equations, so the
  two loops can follow each other. The form exists only at the top level of a
  declaration body. In a class or instance body and in a `let` or
  `where` block, GHC's parser rejects a line that is a bare expression
  **(verified)**, so signatures cannot be repeated there. Anywhere
  else, the same comprehension is the first form: a list of annotated
  terms.

**Empty lists.** A loop over an empty list makes no copies:
`each [ … ]` is `[]`, and an equation, an alternative or a signature
loop leaves nothing behind. If what remains is not valid Haskell, such as a signature
without an equation, GHC reports it.

Loops are run at each expansion, after the clause is selected, as part
of filling the body in (section 6).

#### Spreading

`spread xs` stands for the elements of the list `xs`, in order, in the
sequence where it is written.

| Position | Written | Each element must be |
|---|---|---|
| Argument of an application | `f x (spread xs)` | An expression. |
| Element of a list | `[x, spread xs, y]` | An expression. |
| Component of a tuple | `(x, spread xs)` | An expression. |
| Argument of a type, positional field of a constructor | `T a (spread tys)`, `Con Int (spread tys)` | A type. |
| Component of a tuple type | `(Int, spread tys)` | A type. |
| Element of a list in a type | `'[Int, spread tys]`, `[Int, spread tys]` | A type. |
| Record field in a declaration | `Rec { ident :: Int, spread :: fields }` | `name :: Type`. |
| Constructor in a declaration | `data T = A \| Spread cons` | A constructor term (below). |
| `deriving` list, context | `deriving (Show, spread cs)`, `(Show a, spread cs) => …` | A class; a constraint. |

- `xs` is any list term, in the forms a generator accepts: a variable,
  a list written out, a `:` chain, an `expand`, or an `each [ … ]`.
  An `expand` is expanded first. A term that is not a list is
  `ArgumentNotAList`. Metadata on the list is ignored. Metadata on an
  element, or inside it, is treated as everywhere else: ignored where
  the element gives a name or a type, and erased with the rest
  (section 5).
- In a clause, `spread` cannot be a direct argument of an `expand`
  (`MalformedSpread`). The number of arguments of a use is fixed where
  the use is written.
- Fixed elements can stand on either side of a `spread`, as in the
  table.
- An empty list contributes nothing: `f (spread xs)` is then `f`, and
  `Con (spread tys)` is the constructor `Con` without fields. If what
  remains is not valid Haskell, GHC reports it.
- In a `deriving` clause and in a context, the parentheses are list
  syntax, so a `spread` can stand alone in them: `deriving (spread cs)`
  and `(spread cs) => …` are allowed. An empty list leaves
  `deriving ()` and an empty context, which are valid Haskell.
- A tuple is read as its components written out. If one component is
  left, the result is that component: `(x, spread xs)` with an empty
  list is `x`, as `(x)` is. If none is left, the result is the unit:
  `(spread xs, spread ys)` with two empty lists is `()`. This holds
  for tuple expressions and for tuple types. Elsewhere, a `spread`
  alone in parentheses, `(spread xs)`, is not a tuple: it is allowed
  only as an argument, as in the table.
- In a type, a list written with a tick is a type-level list whatever
  its length: `'[spread tys]` is `'[]` for an empty list, `'[a]` for
  one element and `'[a, b]` for two. This is the way to land a list
  term as a type-level list. A list written without the tick is read
  as brackets once its elements are written out (section 6), so
  `[spread tys]` with one element is the list type `[a]`.
- In any other position, `spread` is an error (`MalformedSpread`). In
  particular it does not work on the two sides of a function arrow; a
  type `a -> b -> c` is built by a recursive type macro.
- An element of the wrong shape for a record field or a constructor is
  `MalformedSpreadElement`. Expression and type elements are checked
  where they land, like every other term (section 6).
- In constructor position the word is capitalised, `Spread`, because
  only an uppercase word parses there.

**Constructor terms.** An element of a `Spread` list is a constructor
written as a term: an uppercase identifier, alone or applied to
arguments. A plain argument is a positional field and gives its type.
An argument written `(name :: Type)` is a named field. A constructor
whose arguments are all named is declared with record syntax; mixing
named and plain arguments is an error (`MalformedSpreadElement`).

```haskell
macro shape = Sum Shape
  [ (Circle, [radius :: Double])
  , (Rect,   [width :: Double, height :: Double]) ]

macro sumType (Sum ty cons) = [d|
    data T = Spread (expand constructors cons)
  |]
  where T = ty

macro constructors cons = each [ c (spread fields) | (c, fields) <- cons ]

expand sumType (expand shape)
-- is compiled as
data Shape
  = Circle { radius :: Double }
  | Rect { width :: Double, height :: Double }
```

The same `constructors` macro declares positional constructors: with
`(Circle, [Double])` it gives `Circle Double`. Inside a `Spread` list,
a positional field cannot carry a kind annotation, since `(a :: Type)`
is read as a field named `a`. A declaration written out in a body keeps
Haskell's own meaning.

A data declaration never loops. It receives its lists through `spread`,
and since a comprehension cannot be written in a type, the list is
usually built by a helper expression macro, like `constructors` here.

#### What does not repeat

`each` and `spread` exist only where Haskell's syntax has room for
them. These have none, and are listed in section 13:

- `do` statements;
- record fields in a construction, an update or a pattern;
- anything in a pattern;
- signatures in a class or instance body and in a `let` or `where`
  block;
- whole declarations, which are repeated by recursion instead
  (section 9).


## 8. Expression macros

An expression macro is expanded wherever an expression can appear: in
bindings, instance methods, `where` and `let` blocks, inside the
arguments of another `expand`, and in generated code. It can also be
expanded where a type is written, if its expansion reads as a type
where it lands (section 4).

The expansion replaces the use as one parenthesised expression
(section 6).

**Arguments are copied, not shared.** An argument is copied once per
occurrence of its variable in the body, and is evaluated at run time as
often as it then occurs:

```haskell
macro twice x = x + x

y = expand twice (expensive 1)    -- y = expensive 1 + expensive 1
```

An expression macro cannot have a body that is exactly a declaration
quotation or a type quotation: such a body makes a declaration or a
type macro (section 3).


## 9. Declaration macros

### Using a declaration macro

A use is a line of its own:

```haskell
expand counter clicks
expand Lib.counter clicks
expand setup            -- arity 0
```

**(Verified:** the parser accepts a bare top-level expression without
any extension; GHC objects only later if it is still there.**)**

- A use can appear at the top level of a module, and as a line of a
  declaration macro's body, where it is a *nested use*.
- A use cannot appear in a `where` or `let` block, or in a class or
  instance body: GHC's parser rejects a bare expression there
  **(verified)**.

### Expanding a declaration macro

The declarations built from the body (section 6) are spliced into the
module **in place of the use**, in order. Nested uses among them are
then expanded, and so are the `expand`s inside the generated
declarations.

```haskell
macro unitTypes []       = [d| |]
macro unitTypes (n : ns) = [d|
    data N = N deriving (Show, Eq)
    expand unitTypes ns
  |]
  where N = n

expand unitTypes [Red, Green, Blue]
-- is compiled as
data Red = Red deriving (Show, Eq)
data Green = Green deriving (Show, Eq)
data Blue = Blue deriving (Show, Eq)
```

- **Generated declarations belong to the using module.** They are not
  exported automatically: a module with an export list must list the
  generated names, as for any other name.
- **Equations are regrouped.** GHC's parser joins adjacent equations of
  one function into a single definition. Expansion can produce such
  equations from different sources: from two nested uses, from a
  loop, or from placeholders that compute the same name. The
  parser cannot join them, nor can it join a generated equation with a
  hand-written one next to the use. So when every use of the module is
  expanded, two adjacent equations with the same name are joined if at
  least one of them was generated by a macro:

  ```haskell
  expand cases describe [Red, Green]   -- generates two equations of describe
  describe _ = "other"                 -- joins them, as the last equation
  ```

  Two hand-written equations are never joined by the plugin. If they
  become adjacent only because what stood between them is gone, a macro
  definition or a use that expanded to nothing, they stay two
  definitions, and GHC reports them as it would have without macros.

### Output restrictions

An expansion cannot contain a macro definition. `macro` cannot be
written in a body (`ReservedName`, section 2), cannot be supplied by an
argument, which is written in a module where it is reserved, and cannot
be the value of a built name (`MalformedMacroName`, section 7). The set
of macros of a module is therefore fixed before any use is expanded,
and no use's meaning depends on the order of expansion. Imports and
the module header cannot occur in a declaration quotation at all, so
the module structure is fixed as well.

### Descriptions

Several macros often need the same description of a type: one declares
it, others generate its instances. Writing the field list in each use
would duplicate it. Putting everything in one macro would mean that
nobody can add an instance later without editing that macro.

The solution is to give the description a name, as a macro of its own
with no arguments:

```haskell
macro user = Record User [userName :: Text, userAge :: Int]
```

Each macro that generates code takes a description as its argument, and
each use expands the description in place:

```haskell
expand record (expand user)
expand deriveToJSON (expand user)
```

Arguments are expanded first (section 4), so `record` receives
`Record User [userName :: Text, userAge :: Int]` and matches it with an
ordinary pattern:

```haskell
macro record (Record ty fields) = [d| … |]
```

- A description is an ordinary expression macro. Its body is never
  compiled as an expression; it only exists to be matched by other
  macros.
- The macros that consume a description are independent of each other
  and of the description. They only agree on its shape.
- A new consumer can be added at any time, in any module that can see
  the description, without touching existing code:
  `expand deriveToSchema (expand user)`.
- The leading tag (`Record`) names the shape. A consumer can have one
  clause per shape it supports, and a use with an unsupported shape is
  reported as `NoMatchingMacroClause`.
- The shapes and tags are a convention between descriptions and their
  consumers; the specification does not fix any. A sum type could be
  described as
  `Sum Shape [(Circle, [radius :: Double]), (Rect, [width :: Double, height :: Double])]`.
- A macro cannot define a description
  ([Output restrictions](#output-restrictions)), so a description is
  always written by hand, as a `macro` clause.

Shorthands for common combinations are ordinary macros. The name of a
macro can be passed as an argument (section 4), and a whole declaration
is repeated by recursion:

```haskell
macro derive _ []       = [d| |]
macro derive d (k : ks) = [d|
    expand k (expand d)
    expand derive d ks
  |]

expand derive user [record, deriveToJSON, deriveFromJSON]
```

### Worked example: JSON records

The description of a record, and four independent consumers. One field
is tagged `Optional` with [metadata](#metadata). The consumers use
[repetition](#repetition) to produce one fragment per field, and five
helper macros: `recordFields`, which builds the fields of the record;
`fieldType` and `parseField`, which treat optional fields differently;
`jsonKey`; and `apply`, which applies a function to a list of
arguments with `<*>`. Their bodies name `object`, `.=`, `.:`, `.:?`,
`withObject`, `ToJSON` and `FromJSON`. These are resolved in the module
that defines the consumers, which imports `Data.Aeson`; a module that
uses them need not (section 11). `Text`, in the description, is
resolved in the module where the description is written. The using
module enables `OverloadedStrings`, since the generated keys are
string literals where aeson expects a `Key`, and literals follow the
module they land in.

```haskell
macro record (Record ty fields) = [d|
    data T = Con { spread :: expand recordFields fields }
      deriving (Show, Eq)
  |]
  where
    T   = ty
    Con = ty

macro recordFields fields =
  each [ field :: expand fieldType f | f@(field :: _) <- fields ]

macro fieldType (_ :@ Optional :: t) = [t| Maybe t |]
macro fieldType (_ :: t)             = [t| t |]

macro deriveToJSON (Record ty fields) = [d|
    instance ToJSON ty where
      toJSON v = object (each [ expand jsonKey ty field .= field v | (field :: _) <- fields ])
  |]

macro deriveFromJSON (Record ty fields) = [d|
    instance FromJSON ty where
      parseJSON = withObject label (\o ->
        expand apply (pure Con) (each [ expand parseField ty o f | f <- fields ]))
  |]
  where
    Con   = ty
    label = show ty

macro apply f []       = f
macro apply f (x : xs) = expand apply (f <*> x) xs

macro parseField ty o (field :@ Optional :: _) = o .:? expand jsonKey ty field
macro parseField ty o (field :: _)             = o .: expand jsonKey ty field

macro jsonKey ty field = key
  where key = show (uncapitalize (dropPrefix (uncapitalize ty) field))

macro fieldNames (Record _ fields) =
  each [ name | (field :: _) <- fields, let name = show field ]
```

```haskell
macro user = Record User [userName :: Text, userAge :@ Optional :: Int]

expand record (expand user)
expand deriveToJSON (expand user)
expand deriveFromJSON (expand user)

columns :: [String]
columns = expand fieldNames (expand user)
```

This is compiled as (fresh names and parentheses simplified):

```haskell
data User = User { userName :: Text, userAge :: Maybe Int }
  deriving (Show, Eq)

instance ToJSON User where
  toJSON v = object [ "name" .= userName v, "age" .= userAge v ]

instance FromJSON User where
  parseJSON = withObject "User" (\o -> pure User <*> o .: "name" <*> o .:? "age")

columns :: [String]
columns = ["userName", "userAge"]
```

A `ToSchema` instance is added later with one more consumer,
`deriveToSchema`, and one more line,
`expand deriveToSchema (expand user)`, possibly in another module.

Notes:

- The description says `Int` and `Optional`; nobody writes
  `Maybe Int`. `recordFields` passes each field, with its metadata, to
  `fieldType`, which declares the field as `Maybe Int`.
  `deriveFromJSON` passes it to `parseField`, which chooses `.:?`. A
  consumer that needs the underlying type, such as a schema generator,
  still sees `Int`.
- `deriveToJSON` and `fieldNames` never mention `Optional` and treat
  `userAge` like any other field: metadata is transparent.
- Choosing per field needs clauses, and a loop has none. That is why
  the choices live in helper macros.
- `record` cannot build its fields in place, because a comprehension
  cannot be written in a type. `recordFields` builds them as a list of
  `name :: Type` terms, and the declaration spreads that list.
- `deriveFromJSON` builds the value positionally, since `do`
  statements do not repeat. It relies on the parsers being in the order
  of the constructor's fields, which holds because both come from the
  same description.
- `recordFields`, `fieldType`, `parseField`, `jsonKey` and `apply` are
  helpers. A library can keep them unexported: the names after `expand`
  in the consumers' bodies are resolved in the library (section 4).
- The key is computed in one place, `jsonKey`, and is a string
  placeholder: the expansion of `expand jsonKey User userName` is the
  literal `"name"`.


## 10. Type macros

A type macro produces a type. It is normally expanded in a type.

```haskell
macro fieldType (_ :@ Optional :: t) = [t| Maybe t |]
macro fieldType (_ :: t)             = [t| t |]
```

`fieldType` takes a field of a description (section 9) and gives the
type the record should declare for it: `Maybe t` for a field tagged
`Optional`, and `t` otherwise.

### Using a type macro

```haskell
origin :: expand pair Int
table  :: Map String (expand Lib.pair Int)
```

A type macro is expanded wherever Haskell expects a type: in
signatures, field types, type synonyms, instance heads, contexts,
annotations `e :: T`, and type arguments, including the types in
generated code. The expansion replaces the use as one parenthesised
type.

A type macro can also be expanded where an expression is written, as
long as its expansion does not land in an expression position of the
result (section 4): in an argument, in the element of a comprehension
that builds a list of types, or in the body of an expression macro
whose own expansion lands in a type.

In a type, `expand` is read by GHC's parser as a type variable. It is
reserved there as it is in expressions (section 2).

### Arguments written as types

In `origin :: expand pair Int`, the argument `Int` is written in type
syntax. Inside a macro body, the argument of a type macro is often a
macro variable bound to something written in expression syntax, such
as a whole field of a description. Both are *terms*, and the patterns
of section 5 apply to both:

| Type syntax | Is the term |
|---|---|
| `T`, `a`, `M.T` | The identifier. |
| `T a b` | The application of `T` to `a` and `b`; matched by the pattern `T x y`. |
| `(a, b)`, `()` | The tuple; the unit. |
| `[a]`, `[a, b]` | The list with those elements. |
| `a : as`, `a : b : []` | The same list as in expression syntax: a chain whose operators are all `:` **(verified: it parses in a type)**. |
| `"text"`, `3`, `'c'` | The literal. |
| `(a :: k)` | The annotated term; matched by `(p :: t)`. |
| `a :@ m` | `a` with metadata `m`. |

Everything else is opaque, as operator expressions are: a function type
`a -> b`, a `forall`, a type with a context, a promoted name or list
written with a tick (`'T`, `'[a]`), any type operator other than `:`
and `:@`, and a chain that mixes `:` with another operator. Such an
argument is matched only by a variable, `_`, or an as-pattern over
them.

Type syntax cannot express every term. Negative and fractional
literals, such as `-1` and `2.5`, are parse errors in a type
**(verified)**, so metadata like `Default (-1)` can only be written in
expression syntax. Metadata that a macro turns into a value is written
in expression syntax in any case: a part taken out of a term written
as a type is itself written as a type, and cannot land in an
expression (section 6).

The argument of a type macro may be any term. It need not read as a
type (section 6), since the macro may only inspect it:
`expand fieldType (userAge :@ Optional :: Int)` is a valid use,
although its argument is not a type. What must be a type is the
expansion, where it lands in the result of the outermost use
(section 6).

### Expanding a type macro

The expansion is built as for any macro (section 6). The body is a
type, so every head variable in it is in a type position, in a name
position as the variable of a `forall`, in the argument of an `expand`
or of a `spread`, or is the name after `expand`.

- **Type variables are copied as written.** A type variable of the body
  that is neither a head variable nor a placeholder goes into the
  expansion under its own name. In a signature it is then one of the
  signature's variables: with `macro withEnv t = [t| env -> t |]`,
  `f :: expand withEnv Int` is `f :: env -> Int`, polymorphic in `env`.
  There is no renaming (section 6).
- **A type body can spread but not loop.** `spread` works in a type,
  as in `[t| T (spread tys) |]` and `[t| HList '[spread tys] |]`. A comprehension cannot be written in a
  type, so the list comes from an argument or from an expression macro
  ([Repetition](#repetition)).


## 11. Names and modules

### Ordinary names are resolved where they are written

Every variable, constructor, type, class, record field and operator in
generated code means what it meant in the module where it was written.
Macro names after `expand` follow the same principle (section 4).

- A name written at a use, in an argument, is resolved in the using
  module. GHC does that, as for the rest of the module.
- A name written in a macro body is resolved in the module that defines
  the macro: with that module's imports, under that module's
  qualifiers, and among that module's own definitions, exported or not.

A body that writes `Map.insert` therefore means the `Map` of its own
module. It works wherever the macro is used, whatever the user
imported, and whatever else the user called `Map` or `insert`.

```haskell
module Data.Assert (assertEq) where

macro assertEq a b =
  if a == b then pure () else assertEqFailed (show a) (show b)

assertEqFailed :: String -> String -> IO ()     -- not exported
```

Here `==`, `pure`, `show` and `assertEqFailed` are the ones in scope in
`Data.Assert`. A module that uses `assertEq` needs none of them in
scope, and `assertEqFailed` need not be exported.

**(Verified with the spike, at uses in another package that imports
none of the names: values; operators, with their fixity; types; data
constructors in expressions; classes in instance heads; record fields
as selectors and in constructions, updates and patterns; names that
the defining module imports qualified or unqualified, including from a
package that the using package does not depend on directly; and names
that the defining module defines and does not export. To confirm: data
constructors in patterns and classes in constraints, which were tried
only between two components of one package. The spike resolves names
by spelling and does not leave out the names a body binds locally; see
section 15.2.)**

Rules:

- **A name that is not in scope where it was written is left as
  written**, and GHC resolves it in the using module. Descriptions
  depend on this. In
  `macro user = Record User [userName :: Text]`, `Record` is a tag,
  `User` and `userName` name things that are still to be generated, and
  only `Text` is in scope where the description is written. The price
  is that a misspelled name in a body is not reported when the macro is
  defined: it falls through to the use, where GHC reports it as not in
  scope.
- **A name that is ambiguous where it was written is an error where it
  lands** (`AmbiguousName`). If a body writes `insert` in a module that
  imports two different `insert`s, nothing is reported when the macro
  is defined. A use at which that `insert` reaches generated code as a
  reference is rejected, with the defining module and the candidates. A
  tag that happens to be ambiguous is therefore harmless: it never
  lands. An uppercase name that is both a type and a constructor is not
  ambiguous: the position where it lands selects the name space.
- **Resolution plays no part in matching.** Patterns compare names as
  written (section 5): a tag `Sum` matches the pattern `Sum` even if a
  real `Sum` is in scope where one of them was written. What a name was
  resolved to matters only where the name lands in generated code.
- **A name that lands in a binding position is not resolved.** The
  function, type, constructor, class or field that it names is defined
  in the using module. There is one exception: a method defined in an
  instance body refers to the method of the class, and is resolved like
  any reference **(verified)**.
- **A reference to a name that the same outermost use defines is not
  resolved either.** If a declaration body defines `describe` and also
  calls it, the call means the `describe` that is being generated,
  whatever `describe` means in the module that defines the macro. This
  is judged on the result of the outermost use (section 4), not on a
  body: when the use is complete, every name that its declarations
  bind at top level, of any sort (functions, types, constructors,
  fields, classes and their methods, type families, pattern synonyms,
  among others), is left as written wherever the same result refers
  to it, unqualified and in the same name space. It makes no difference
  how the definition and the reference came to be there: written in one
  body, in two clauses, in a nested use, or supplied by an argument,
  through a head variable or an alias. In `enum` (section 7) the
  constructors come from `cons` and the equations of `describe` refer
  to them through `let Con = c`; they mean the constructors being
  generated, even if the list was written in a module that has another
  `Red` in scope. A qualified reference such as `M.describe` is never
  affected.

  The rule stops at the outermost use. Two separate uses do not see
  each other's definitions: with `expand record (expand user)` and
  `expand deriveFromJSON (expand user)` as two declarations, the
  instance refers to `User` as the description wrote it. What is in
  scope where the description is written is judged on its module after
  expansion, when GHC has resolved it (section 14). There are three
  cases:
  - The module of the description also holds the
    `expand record (expand user)`, as in section 9. `User` is then in
    scope there as the generated type, and means the generated type at
    every use of the description, in any module.
  - No `User` is in scope where the description is written. The name
    is left as written and resolved at the use, which gives the
    generated type if the module of the use generates or imports it.
  - Another `User` is in scope where the description is written. The
    instance is for that one.

  The third case is easy to reach with a common name. Take
  `macro item = Record Item [id :: Int]`, written in a module where
  `Prelude.id` is in scope, and the two uses in another module: the
  instance refers to `Prelude.id`, not to the generated field, and may
  still typecheck. The plugin warns about it
  (`GeneratedNameMismatch`): a name lands as a reference, was resolved
  to an entity in the module where it was written, and another
  outermost use of the using module generates a top-level definition
  with the same spelling in the same name space. The message names both
  entities. The remedy is to group the uses in one, as `derive` does
  (section 9), or to write the description in the module that
  generates its type. Definitions written by hand do not count: a
  library body whose private `helper` meets a `helper` of the user is
  the ordinary case that resolution exists for. The warning concerns
  uses outside the module where the name was written. Inside that
  module the name is left as written (below), and GHC itself reports
  the two meanings as an ambiguous name.
- **Built names are resolved in the using module**, which is the
  module of the outermost use (section 4), however many modules the
  macros in between come from. A name computed by a name binding
  (section 7) occurs in no body, and usually names something that a
  macro generates at the use. An alias, a placeholder bound to a single
  variable, is not a built name: it keeps the origin of the identifier
  it stands for, so moving a name into an uppercase position does not
  change what it means.
- **Names implied by syntax follow the using module**: the conversion
  behind a string literal under `OverloadedStrings`, behind a numeric
  literal, or behind `do` under `RebindableSyntax`. See
  [Language extensions](#language-extensions).
- **A body can still write `M.helper`** in its own module `M`. It is an
  ordinary qualified name, resolved where it was written, and means the
  same as plain `helper`.

**Uses in the defining module.** When a macro is used in the module
that defines it, the plugin leaves the names of the body as written.
It cannot do otherwise: the uses of a module are expanded before GHC
has resolved that module's names. GHC then resolves them in the same
module, which gives the same meaning, unless a local variable around
the use has the same name. The plugin rejects that case
(`MacroNameCaptured`):

```haskell
macro total xs = sum xs

f sum = expand total [1, 2]     -- in the defining module: an error
```

In any other module the same line is accepted, and `sum` is the one
that `total` meant: a resolved name is not looked up among the local
variables of the use **(verified)**. The error therefore means that
the use would mean something else in another module. Precisely:

- *The names that count* are those written in a macro clause of this
  module that land in generated code as a reference and are in scope at
  the top level of this module. These are the names that would have
  been resolved had the use been elsewhere. Tags, built names, binders
  and names that the same outermost use defines do not count. Nor does a name that is
  in scope nowhere, such as a field that is still to be generated: it
  is resolved at the use in every module.
- *The local variables that count* are all those in scope where the
  name lands, whether the user wrote them around the use or an
  expansion put them there from an argument. With
  `macro lam v e = \v -> e`, the use
  `expand lam sum (expand total [1, 2])` is rejected too. A variable
  renamed by hygiene never counts: its name is fresh.
- *The clauses that count* are all the clauses of this module, however
  they are reached: through a macro passed by name, or through a
  description of this module that another module's macro expands.

**What has to be reachable.** A resolved name refers to the module that
defines the entity. That module is always available to the using
module: it belongs to a package that the macro's package depends on, or
to the using package itself, where it is reached through the chain of
imports that leads to the macro. A name of a module of the same package
that no import leads to would be rejected ("attempting to use module …
which is not loaded") **(verified on 9.10.3 and 9.12; 9.14.1 accepted
it in the one case tried, which should not be relied on)**.

### Language extensions

Generated code is compiled as part of the using module, with that
module's language extensions. If an expansion needs an extension, such
as `FlexibleInstances` for a generated instance, the using module must
enable it. The documentation of a macro should list the extensions its
expansions need.

The line between the two modules is the parser. A body is parsed with
the extensions of the module that defines the macro (section 3), so an
extension that GHC enforces only while parsing is needed there and not
at the use. An extension that GHC enforces after parsing, in the
renamer or the typechecker, is needed in the using module.

### Export and import

Macros follow Haskell's rules for values, applied by the plugin.

- A module without an export list exports all its macros. A module with
  an export list exports the macros it lists by name:
  `module Lib (swap, helper) where`.
- `import Lib` makes all exported macros of `Lib` visible, both
  unqualified and as `Lib.swap`. `import Lib (swap)`,
  `import Lib hiding (swap)`, `import qualified Lib` and
  `import Lib as L` behave as they do for values.
- A module re-exports an imported macro by listing it in its export
  list, or with `module Lib` in its export list. The re-exporting
  module must be compiled with the plugin.
- A `module` item in an export list means what it means for values.
  `module Lib` exports the macros of `Lib` that are visible both
  unqualified and as `Lib.name`: after `import Lib (swap)` that is
  `swap` alone, and after `import qualified Lib` it is none. `module M`
  in the export list of `M` itself exports all the macros `M` defines.
  The item is left in place for GHC, which handles the ordinary
  entities, unless the named module exports only macros
  ([Warnings](#warnings)).
- A name that is visible as two different macros, unqualified or under
  one qualifier, is ambiguous where it is used (`AmbiguousMacro`),
  whether the two come from two imports or from an import and the
  module itself. Qualify the
  use, or narrow an import.
- Macros are not available through a `{-# SOURCE #-}` import.

**Lists that GHC also reads.** GHC knows nothing about macros and
rejects a list item that names nothing it knows. A name can also denote
a macro and an ordinary entity at once, since the namespaces are
separate. The plugin therefore decides, for each item that names a
macro, whether GHC should still see it:

- *In an import list*, the plugin reads the interface of the imported
  module, including its macro table (section 14), which says exactly
  what that module exports. An item that
  names one of its macros selects the macro, or, in a `hiding` list,
  hides it. The item is kept for GHC
  if the module also exports an ordinary entity of that name, and
  removed otherwise.
- *In an export list*, an item that names a visible macro exports the
  macro. The item is kept for GHC if the module itself defines an
  ordinary entity of that name at its top level, as its source shows,
  and removed otherwise.

Only a plain name in such a list can name a macro. An item with a list
of its own, such as `Foo(..)`, or with a `type` or `pattern` keyword,
is left to GHC, even if a macro `Foo` is visible.

One case is therefore not supported: a module that has a macro `m`
visible cannot re-export, by the plain name `m`, an ordinary entity `m`
that it only imports, or that a Template Haskell splice or a macro
generates. The item is removed, and the entity is not exported. Give
one of the two another name, or re-export with `module M`.

### Warnings

GHC does not see macros, so it would call an import redundant when only
its macros are used. The plugin prevents the false warnings
**(verified with `-Wall -Werror`: all three appear without the plugin's
intervention and none with it)**:

| Case | GHC would report | What the plugin does |
|---|---|---|
| An import that does not list the names it brings in (with no list, or with a `hiding` list), through which a macro is used, of a module that also exports ordinary names | `-Wunused-imports`, if none of those names is used | Marks the import as used. |
| An import of the same form, through which a macro is used, of a module that exports only macros | `-Wunused-imports` | Rewrites it to `import M ()`, keeping `qualified` and `as` (to confirm: only a plain `import M` was tried; section 15.2). |
| `module M` in an export list, where `M` exports only macros | `-Wdodgy-exports` | Removes the item. |

The last two are safe by construction: a module that exports only
macros has no ordinary name that anyone could be using.

An import that lists the names it brings in is not marked as used. Once
the macro names are removed from the list, GHC judges what is left, and
a list left empty is never reported. One kind of item needs care: a
name that is both a macro and an ordinary entity of the imported
module. GHC keeps seeing the item, and judges it by the ordinary
entity alone. So when the macro is used, the plugin marks that
ordinary entity as used; and the plugin never reports such an item as
an unused macro, since it may be there for the entity.

The plugin steps in only for an import through which a macro was
actually used. A macro is used through an import when its name, written
in the module, is resolved through that import: after `expand` in the
module's code or in one of its macro bodies, in the export list, or as
an argument that the receiving macro then expands. It is also used
when a `module M` item of the export list re-exports it, although its
name is written nowhere: a module that only re-exports the macros of
another gets no warning. An import from which
nothing at all is used keeps GHC's own warning, which is then
correct. Since the plugin removes macro
names from import lists before GHC sees them, it reports an unused one
itself: an item of an import list that names a macro the module never
uses is `UnusedMacroImport`. Items of a `hiding` list are never
reported. That warning belongs to GHC's
`-Wunused-imports`: it is given when that flag is on, and is an error
under `-Werror` **(verified: a warning emitted by the plugin can be
attached to that flag and follows it)**.

Warnings about generated code are left to GHC. They are true of the
code that was generated, and are reported at the use, as for code a
Template Haskell splice generates: a generated function that is never
used, a missing signature, a binder named by an argument that shadows
another name, an incomplete pattern match. A macro should generate code
that compiles without warnings, signatures included; a loop can repeat
signatures at the top level of a declaration body (section 7).

In the module that defines a macro, an import or a private definition
that only macro bodies use counts as used: GHC gives no unused-import
or "defined but not used" warning for it **(verified)**.

There is one exception to leaving generated code to GHC. The author of
a macro never sees GHC's warnings
about a body, because the body is removed from the defining module, and
the user cannot fix them. So an unused local binder of a body is
reported by the plugin when the macro is defined
(`UnusedMacroLocal`), and never at a use: fresh names start with an
underscore, which GHC does not report **(verified for an ordinary name
with an underscore)**.


## 12. Termination and diagnostics

### Termination

A body can expand its own macro, directly or through others. Three
checks keep expansion finite:

- **Repeated use.** A use that is reached again while it is being
  expanded, with the same macro and identical arguments (section 5),
  can never finish. It is rejected with `MacroCycle` and the chain of macros
  involved.
- **Depth limit.** A chain of nested expansions deeper than 1000 is
  rejected with `MacroExpansionTooDeep`. A recursive macro therefore
  handles a list of about 1000 elements. The chain is the one shown in
  error messages ("in the expansion of …"): it grows when an expansion
  contains a use that is expanded in turn. Uses nested in the arguments
  of a use do not make it deeper, since they are written out and
  therefore finite; they count toward the size limit.
- **Size limit.** One [outermost use](#order-of-expansion) can cause at
  most 100000 expansions in total, the uses inside its arguments
  included. No term handled along the way, an argument or an expansion,
  can have more than 1000000 syntax nodes. Either excess is
  `MacroExpansionTooLarge`. The second limit catches a macro that
  doubles its argument at every step, which would exhaust memory long
  before the depth limit.

The depth limit and the two size limits are defaults. Each can be
changed with an option of
the plugin, for a component or for one module: `max-depth`,
`max-expansions` and `max-nodes`, as in
`-fplugin-opt=Macrame:max-depth=5000`.

After one of these errors, or an expansion error in a nested use, the
rest of that use's expansion is abandoned, so the error is reported
once.

### Locations

Generated code carries the source location of the outermost use that
produced it. Arguments keep their own locations. An error GHC reports in
generated code therefore points at the use, and an error in an argument
points into the argument.

Errors the plugin reports carry the expansion chain, innermost first:

```
Lib.hs:12:7: error: [Macrame] No clause of 'allOf' matches this use
    expand allOf (x ++ ys)
  in the expansion of Lib.allOf, used at Lib.hs:12:7
  in the expansion of Lib.checked, used at Lib.hs:12:7
```

Errors GHC reports later (scope, type) carry no chain. To inspect what
a macro produced, `-fplugin-opt=Macrame:dump-expansions` prints each
module after expansion.

### Errors

Definitions:

| Name | Condition |
|---|---|
| `ReservedName` | `macro` or `expand` defined, bound, imported by name, or given to a macro as its name; `macro` used as an ordinary name; in a macro clause, `each`, `spread`, `Each` or `Spread` used unqualified as an ordinary name, a variable, a placeholder, a tag or the name of a macro. |
| `MalformedMacroHead` | A clause without an unqualified name, or with a pattern form section 5 does not allow. |
| `MalformedMacroBody` | A clause with guards or several right-hand sides. |
| `MacroArityMismatch` | Clauses of one macro with different numbers of patterns. |
| `MixedMacroKinds` | Clauses of one macro with bodies of different kinds. |
| `DiscontiguousMacroClauses` | The clauses of one name do not form one block, whether a macro was split or a name was used for two macros. |
| `MalformedNameBinding` | A `where` item, or a `let` qualifier of a loop, that is not `Placeholder = NameExpr`; a cyclic binding; a placeholder or a loop variable with the name of a head variable, or of another placeholder or loop variable in scope; a string placeholder that is uppercase, used in a name expression, or written where an identifier is required. |
| `MalformedMetadata` | An operator chain that mixes `:@` with another operator, in a clause or in an argument at a use. |
| `QuotationInMacro` | A Template Haskell quotation in a body, other than `[d\| … \|]` or `[t\| … \|]` as the whole body, or in an argument of an `expand`. |
| `MalformedEach` | An `each` that is not in front of a comprehension or a prefix equation; a comprehension that stands as a line of a declaration body and whose element is not a signature `name :: Type`; an `Each` that is not the outermost word of a case alternative's pattern; a qualifier of a loop that is neither a generator nor a `let` of name bindings; a generator whose pattern has a form that section 5 does not allow; a repeated equation or alternative with several guarded right-hand sides. |
| `MalformedSpread` | A `spread` or `Spread` in a position that section 7 does not list, or as a direct argument of an `expand`. |

Uses and expansion:

| Name | Condition |
|---|---|
| `MalformedExpand` | `expand`, written where an expression or a type goes, not applied to a name. |
| `UnknownMacro` | The name after `expand` is not a visible macro. |
| `AmbiguousMacro` | A macro name, as written after `expand` or in an export list, is visible as two different macros. |
| `WrongNumberOfArguments` | A use whose number of arguments is not the macro's arity. |
| `MacroKindMismatch` | A declaration macro expanded anywhere but in a declaration line, an argument included; an expression or type macro expanded as a declaration line (section 4). |
| `NoMatchingMacroClause` | No clause matches the use. |
| `ArgumentNotAName` | An argument in a name position that is not an identifier that could be written there; an argument in a name expression that is neither an unqualified identifier nor a string literal (an alias also accepts a qualified identifier), or that is a fresh name. |
| `ArgumentNotAType` | A term that does not read as a type lands in a type position of the result of an outermost use. |
| `ArgumentNotAList` | The list of a generator, or the argument of a `spread`, is not a list. |
| `TypeInExpression` | A term written as a type lands in an expression position of the result of an outermost use. |
| `NoMatchingElement` | An element of a list that the pattern of its generator does not match. |
| `MalformedSpreadElement` | An element spread into record fields that is not `name :: Type`; an element of a `Spread` list that is not a constructor term, or that mixes named and plain arguments. |
| `NamePrefixMismatch` | `dropPrefix p e` where `e` does not start with `p`. |
| `MalformedMacroName` | A placeholder used as an identifier whose value is not a valid identifier of the placeholder's class, or is a reserved word, `macro` or `expand`. |
| `AmbiguousName` | A name written in a body, ambiguous in the module where it was written, lands as a reference in generated code (section 11). |
| `MacroNameCaptured` | In the module that defines a macro, a name written in one of its clauses and in scope at its top level lands as a reference inside the scope of a local variable of the same name (section 11). |
| `MacroCycle` | A use is reached again while it is being expanded, with identical arguments. |
| `MacroExpansionTooDeep` | Nested expansions exceed the depth limit. |
| `MacroExpansionTooLarge` | One outermost use causes more expansions than the size limit, or handles a term above the node limit. |

Warnings:

| Name | Condition |
|---|---|
| `UnusedMacroParameter` | A head variable, placeholder or loop variable used nowhere in its clause: neither in the body, the qualifiers of its loops included, nor in the `where` part. Not reported if its name starts with `_`. |
| `UnusedMacroLocal` | A local binder of a body that the body never uses. Reported when the macro is defined. |
| `UnusedMacroImport` | An item of an import list, not a `hiding` list, names a macro that the module never uses, and names no ordinary entity of the imported module. Follows `-Wunused-imports`. |
| `GeneratedNameMismatch` | A name lands as a reference, was resolved to an entity in the module where it was written, and another outermost use of the using module generates a top-level definition with the same spelling in the same name space (section 11). |
| `MetadataOperatorInScope` | A module compiled with the plugin defines an operator `:@`, or imports a module that exports one without hiding it. |


Each warning is governed by a GHC flag where one fits, and by an option
of the plugin otherwise:

| Warning | Governed by |
|---|---|
| `UnusedMacroImport` | `-Wunused-imports` |
| `UnusedMacroParameter` | `-Wunused-matches` |
| `UnusedMacroLocal` | The flag GHC would have used for the same binder: `-Wunused-matches` for a pattern variable, `-Wunused-local-binds` for a name defined by a `let` or a `where` block. |
| `GeneratedNameMismatch` | On by default. Off with `-fplugin-opt=Macrame:no-warn-generated-name-mismatch`. |
| `MetadataOperatorInScope` | On by default. Off with `-fplugin-opt=Macrame:no-warn-metadata-operator`. |

- A warning governed by a GHC flag follows that flag exactly: it is
  given when the flag is on, is an error under `-Werror`, and is
  silent under the flag's `-Wno-…` form **(verified for
  `-Wunused-imports` only; section 15.2)**.
- The two warnings governed by an option have no flag of their own, so
  they are errors under `-Werror`, like any such warning of GHC.
- Flags and options can be given for one module with an `OPTIONS_GHC`
  pragma, so a single file can opt out.


## 13. Not in this version

- **Pattern macros.** Macros that expand in a pattern position.
- **Repetition of `do` statements.** Effects are sequenced by an
  expression built by recursion, as `apply` does in section 9.
- **Repetition of record fields in a construction, an update or a
  pattern.** A value is built positionally. `Con { spread = … }` parses
  and could carry them later; what its elements would be is undecided.
- **Spreading in a pattern.** A macro cannot bind the fields of a
  positional constructor: that needs one fresh variable per field, and
  nothing generates those. A record constructor is matched with
  `Con{}`, and its fields are read with their selectors.
- **Repetition of whole declarations by a loop.** They are repeated by
  recursion (section 9).
- **Repetition of signatures in a class or instance body and in a
  `let` or `where` block.** A loop repeats signatures only at the top
  level of a declaration body (section 7); GHC's parser has no room
  for the form elsewhere.
- **Skipping elements and conditions in a loop**, a choice per element
  inside a loop, and loops over two lists in step. Choices are made by
  helper macros with several clauses, as in section 9. A list is filtered by a recursive macro (section 7).
- **Inspecting declarations.** A macro sees only its arguments. It
  cannot look up the fields of a type declared elsewhere. The
  description of a type is shared through a
  [description](#descriptions) instead.
- **Receiving an unexpanded use.** Arguments are always expanded before
  a macro sees them (section 4).
- **Errors defined by a macro.** A macro cannot reject a use with a
  message of its own. An argument that no clause accepts is reported
  as `NoMatchingMacroClause`.
- **Guards**, and macros that call user functions at compile time. Both
  need staging.
- **Matching inside operator expressions**, which needs fixities, and
  inside function types and other opaque types (section 10).
- **Arguments converted to patterns.**
- **Renaming of type variables** bound in a body, and of variables
  bound by a record wildcard.
- **Operator names** built by name bindings; numbers as name parts.
- **Open macros**, extended with clauses from other modules.
- **Re-exporting an ordinary entity under the name of a visible
  macro**, when the module only imports that entity, or when a Template
  Haskell splice or a macro generates it (section 11).
- **Local uses of declaration macros**, in `where`, class or instance
  bodies. GHC's parser rejects a bare expression there, so this cannot
  be added with the present syntax.
- **Substitution into names stored as text**: record dot syntax and
  labels (section 6).
- **HLS.** It is not supported, and nothing has been tried with it.
  HLS runs parse plugins, but may parse a module before the interfaces
  of its imports exist; cross-module macros would then need another
  source for the macro tables, such as the imported module's source.
  This is the largest known obstacle to adoption.
- **Macros at the GHCi prompt.** Modules loaded into GHCi are expanded
  like compiled ones, and reloading after a change to a macro works
  **(verified with the spike)**. An expression typed at the prompt is
  not expanded: GHC does not run the plugin on it **(verified)**.
- **Template Haskell quotations in bodies and arguments**, which would
  let a macro produce a `Q Exp` or `Q [Dec]` value (section 3). Hygiene
  through quotations and their nested splices has not been studied.


## 14. Implementation notes

These record how the specification can be met, and what has been
established so far.

**Supported compilers.** GHC 9.10.3 is the primary target; 9.12.2,
9.12.4 and 9.14.1 are also tested. The spike's plugin compiles on all
four with three small conditional sections, because the GHC API differs
between them, and its test project gives the same results on each
**(verified)**. One optional case differs: a name of a module that no
import leads to is rejected on 9.10.3 and 9.12 and was accepted by
9.14.1 (section 11).

**Pipeline.**

1. Nothing happens before parsing. The plugin does not change the
   language extensions of a module; an earlier version of the spike
   enabled `TemplateHaskellQuotes` from `driverPlugin`, which works
   **(verified)** but was decided against (section 2).
2. `parsedResultAction` receives the parsed module. If the parser has
   recorded errors, the plugin does nothing and lets GHC report them:
   it is called even then **(to confirm: the spike has no record of
   this case; section 15.2)**. If the parser fails
   outright, the plugin is not called at all **(verified)**. Otherwise
   it collects and
   removes the `macro` clauses, loads the macro tables it needs,
   expands every use, and rewrites the import and export lists. Its own
   warnings are added to the parser's, and can belong to one of GHC's
   warning flags **(verified for `-Wunused-imports`: the warning is
   printed with the flag, is an error under `-Werror`, and disappears
   with `-Wno-unused-imports`)**.
3. `renamedResultAction` marks as used the imports through which a
   macro was resolved, where section 11 says so (imports that do not
   list the names they bring in, and items that name both a macro and
   an entity), by adding one of the import's
   ordinary names to the set of used names that GHC consults when it
   reports unused imports **(verified: the warning disappears, also
   under `-Werror`)**. The spike does this for every import that
   provides macros; restricting it to the imports actually used is
   untested. The same action resolves the ordinary names of the
   module's own macro clauses (below).
4. `typeCheckResultAction` stores the module's macro table as a module
   annotation, which GHC writes to the interface file. No code runs to
   produce it **(to confirm: the spike has no record of this;
   section 15.2)**.

**Macro tables.** The table of a module holds all its macros, exported
or not, since an exported macro can expand an unexported one. It
holds what the ordinary names of their clauses were resolved to
(below). It
records which of them the module exports: the plugin removes macro
names from the export list GHC sees, so the rest of the interface says
nothing about them. It also
holds the module's macro scope: for each macro name visible in the
module, the module that defines it. That is what allows a name written
in a body to be resolved "in the module where it is written" when the
body is expanded elsewhere. Expanding a body can therefore require the
table of a module that the using module does not import. The scope
therefore names each module by its unit and its module name, and the
table is loaded by that identity, not by looking the name up as an
import **(verified in three cases: a module of the same component that
the component does not expose, the same module seen from another
component, and a module of a package that the using component does not
depend on directly)**.

**How a clause is stored.** A table stores each clause as source text
and parses it again where it is expanded. Parsed syntax cannot be
stored directly: GHC's generic serialiser for annotations handles
strings but fails on the types the parsed tree is made of, such as
names and source locations **(to confirm: the spike has only ever
stored strings; section 15.2)**. The spike stores strings only. The alternative, a hand-written serialiser for the whole syntax
tree, would have to follow GHC's tree from version to version, and was
rejected for that reason.

Storing text has these consequences:

- The table also stores what is needed to parse the text the same way
  again: the language and extensions of the defining module, since a
  body is read with them (section 3), and the file and position of each
  clause, so that locations in diagnostics point at the definition.
- The text of a clause is cut out of the buffer that the parser read,
  using the buffer offsets that GHC records with every location
  **(verified: the text is exact, for clauses of several lines and
  after non-ASCII characters)**. Line and column would not do: in a
  module that uses CPP they refer to the file, while the buffer holds
  the preprocessed text. Printing the parsed tree back is not reliable
  enough.
- In a module that uses CPP, the stored text is therefore the clause
  after preprocessing, with the defining module's CPP settings, and its
  recorded position is the one in the original file **(verified)**.
- Each use parses the clauses it needs, with the stored extensions and
  not its own **(verified: a clause that uses `\case`, or a
  quotation, parses in a Haskell 2010 module that enables neither, and
  fails there when parsed with that module's own extensions; checked
  for a module of the same component and for one whose interface is
  read from disk)**. The cost of this on a large project is unknown. A
  module's own clauses, and tables already parsed in the same
  compilation, need not be parsed twice.

**Cross-module tables.** An importing module reads the annotations of
its imports during its own parse: from the home package table for
modules of the same package, and from the `.hi` file otherwise
**(verified for both)**. The table must be read through GHC's annotation
environment; reading the annotation field of an already loaded external
interface makes GHC panic **(verified)**.

**Recompilation.** The plugin declares itself pure, so unchanged
modules are not recompiled **(verified)**. A module that uses macros of
module `A` registers `A`'s interface file as a dependency; without this
it is not recompiled when a macro body changes **(verified: correct
with the dependency; to confirm: stale without it, since the spike has
no switch that leaves it out; section 15.2)**. A module that GHCi interprets has no
interface file, and registering a file that does not exist makes the
load fail **(verified)**. In that case the dependency is on `A`'s
source file, and on the source files of the modules of the same
package whose tables are read without being imported, since no
interface file carries their changes up the chain of imports
**(verified: in GHCi, after editing a helper macro two imports away,
`:reload` recompiles the using module, which sees the new clause)**.
The interface-file scheme is coarse: any change to `A`'s interface
recompiles the modules that use its macros. A finer scheme, such as a
dependency on a hash of the macro table alone, is left to the
implementation. With names resolved in the defining module, an
expansion can read the table of a module that the using module does not
import, and must be redone when that table changes. The coarse scheme
already ensures this: the interface of each module on the chain of
imports records the interface file it depends on, so a change travels
up the chain **(verified: after editing a helper macro two imports
away, the using modules are recompiled and see the new clause; to
confirm: with no change, nothing is recompiled; section 15.2)**. A finer scheme has to provide it
explicitly, for example by storing in each table a fingerprint of the
tables it refers to, as the spike does.

**Resolving ordinary names.** A name in a body cannot be resolved when
the body is removed, at parse time. The plugin keeps the names that
occur in the module's clauses and, in `renamedResultAction`, when GHC
has resolved the module, looks each one up in the module's scope
**(verified)**. The table stores, per spelling and name space, the
module that defines the entity and its name there. At a use in another
module, such a name is emitted as a GHC "original" name, which names an
entity by its defining module and is looked up neither among the using
module's imports nor among its local variables **(verified)**.

Details established with the spike:

- GHC keeps record fields in a name space of their own, while the
  parser gives a field the name space of variables. The table records
  the field's name space, and the original name uses it
  **(verified)**.
- The names of the module itself that a clause refers to are added to
  the set of names that GHC keeps alive, the one that serves the names
  mentioned in Template Haskell quotations. Without this, a name that
  is not exported is missing from the interface and the use fails
  **(verified, both ways)**.
- The imports that only clauses use are marked as used, like the
  imports of step 3. Only imported names can be marked: marking a name
  that the module defines makes GHC panic **(verified)**. GHC gives no
  "defined but not used" warning for the names kept alive
  **(verified)**.

Not yet tried (section 15.2):

- The lookup has to leave out the names that a body binds locally,
  using the binding structure that hygiene needs anyway.
- The names that an outermost use defines are known only at the use.
  The table keeps what each name was resolved to; when the result of
  an outermost use is complete, the plugin collects the names that its
  declarations define at top level and emits the references to them as
  written, not as original names.
- An uppercase name written in an expression can land in a type
  (section 6), so it has to be looked up in both name spaces.
- `GeneratedNameMismatch` needs the top-level names that the
  expansions of a module define, which are known when every use of the
  module is expanded.
- `MacroNameCaptured` needs the binding structure of the code around a
  use in the defining module. It also needs to know which names are in
  scope at the top level of the module, which is known only after GHC
  has resolved the module: the check belongs in `renamedResultAction`,
  not at parse time.

**Terms.** Head patterns, argument expressions and argument types are
three different syntax trees in GHC. The implementation needs one term
representation covering all three, with the list, parenthesis and
metadata rules of section 5 and the correspondence of section 10.
Each identifier of a term records the module in which it was written,
for the resolution of macro names and of ordinary names, and what it
was resolved to there, if anything.

Most identifiers are the same type in the parsed tree, whatever their
position, so substitution can be a generic traversal. The exceptions
are the names GHC stores as text (section 6).

A term cannot always be stored in the tree it is copied into: the
argument of a type macro in a body may be bound to an expression, which
GHC's type syntax cannot hold. An `expand` in a body therefore has to
be expanded as part of the substitution that fills in its arguments,
before the result is converted back to GHC syntax.

**Hygiene** needs the binding structure of a body: which occurrences
each local binder scopes over. This is determined by syntax alone, but
it means implementing Haskell's scoping rules for every binding form,
including `where` blocks that scope over guards, and `do` blocks.

**Considered and rejected: a marker for macro variables.**

In a body, nothing distinguishes a name bound in the `where` part from
an ordinary Haskell name: the reader has to look it up. A marker on
such names, the suffix `#`, was considered and rejected. The findings
are kept here as a record of why, and so that the idea is not examined
again from scratch.

- *Candidates.* A marker has to parse in every position a placeholder
  can occur: type name, constructor, field, type variable, signature,
  binder, pattern. Tested on GHC 9.10.3 and 9.14.1:

  | Marker | Result |
  |---|---|
  | `#` suffix (`Con#`, `field#`) | Parses everywhere, with `MagicHash`. |
  | `_` suffix (`Con_`, `field_`) | Parses everywhere, without an extension. |
  | `'` suffix | Parses everywhere, but is too common in ordinary code to act as a marker. |
  | `$` splice (`data $T = …`) | Parse error in binder positions. |
  | `_` prefix | `_Con` is a variable, so uppercase placeholders cannot be marked. |

- *`#` is the preferred candidate.* It is rare in ordinary code, so it
  reads as a marker, and it allows a check that `_` cannot: a `#` name
  in a body that the `where` part does not bind can be rejected,
  whereas today a misspelled placeholder silently becomes a literal
  identifier. `_` collides with names such as `mapM_`, which rules that
  check out.
- *Costs of `#`.* A module that defines such a macro would have to
  enable `MagicHash`, as it enables `TemplateHaskellQuotes` for
  quotations (section 2). With the extension on, `x#y` is read as
  `x# y`, an application, and no longer as the operator `#`
  **(verified)**; `x # y` is unaffected. A body that uses real unboxed
  names (`Int#`, `I#`) would need an exception.
- *Scope of the marker.* Two variants were compared on the JSON example
  of section 9. Marking head variables as well is consistent but makes
  small macros noisy: `macro swap (a#, b#) = (b#, a#)`. Marking only
  the names bound in the `where` part gives the marker one meaning,
  "defined below", and leaves macros without a `where` part unchanged.
  The example uses the repetition syntax of that time, since replaced
  (section 7):

  ```haskell
  macro deriveToJSON (Record ty fields) = [d|
      instance ToJSON ty where
        toJSON v = object [ key# .= field# v ]
    |]
    where
      (field# :: _) = each fields
      key# = show (uncapitalize (dropPrefix (uncapitalize ty) field#))
  ```

  The second variant was the better of the two. Neither was adopted.


## 15. Open questions

Everything that is undecided or unverified, as of the last revision of
this document. Section 15.1 lists decisions about the language and the
plugin's behaviour; 15.2 lists facts to establish by experiment; 15.3
lists what was set aside on purpose.

### 15.1 To decide

No decision about the language is open. What is left is four points
that are deliberately left to the implementation:

- **The spelling of the fresh names** made by the hygiene rule. Two
  constraints are fixed (section 6): starting with an underscore, and
  unwritable in source. The names should also be readable in GHC's
  messages.
- **The recompilation scheme.** Depending on the interface file of the
  module that provides a macro is correct but coarse. A finer scheme,
  such as a dependency on a hash of the macro table, is optional
  (section 14).
- **GHC's advice for a partly unused import.** In
  `import M (swap, helper)`, where `swap` is a macro in use and
  `helper` is an unused ordinary name, GHC says that the whole import
  is redundant. The warning is deserved, but its advice is wrong.
  Splitting such an import in two would fix the message and has not
  been tried.
- **The export-list rule** reads only the module's own source
  (section 11). If it proves too intricate to implement, the fallback
  is to export every macro of a module, with no control.

The limits of repetition (no fresh variables per element, no record
fields by name, no two lists in step, no choice per element) are not
open questions; they are listed in section 13.

### 15.2 To verify

The mechanisms the plugin relies on have been tried in the spike
(section 14), with the exceptions listed here. Seven things remain.
The first six need an implementation; the last can be settled with
the spike:

1. **The cost of parsing stored clauses again** on a large project
   (section 14). That it works is established; how much time it takes
   is not.
2. **Resolving ordinary names with the binding structure of a body**
   (section 14): leaving out the names a body binds locally and the
   names that the outermost use defines, looking an uppercase name up
   in both name spaces, and detecting a capture in the defining
   module. The spike resolves names by spelling only.
3. **The expansion rules themselves.** Everything marked "(verified)"
   about syntax means that it parses. No macro has ever been expanded
   by an implementation; the stated expansions were derived by hand,
   and checked by hand in two independent reviews.
4. **Marking only the imports through which a macro is used**
   (sections 11 and 14). The spike marks every import that provides
   macros, so an import from which nothing is used does not yet keep
   GHC's own warning. Splitting a partly unused import (section 15.1)
   has not been tried either.
5. **Attaching the plugin's warnings to GHC's flags** (section 12).
   The mechanism is established for `-Wunused-imports`. It has not
   been tried for `-Wunused-matches` and `-Wunused-local-binds`, nor
   has a warning without a flag been checked under `-Werror`.
6. **Uses and substitution in the less common places** (sections 4
   and 6): types inside patterns, view patterns, splices, `deriving`
   and `via`, and the names and types of pragmas. The rule is that
   every expression, type and identifier of the parsed tree is
   reached; that the tree offers each of them in a usable form has not
   been checked.
7. **Six claims to confirm.** Each was stated as verified in an earlier
   revision, but the spike's README has no record of the test. They
   are marked "to confirm" where they occur:
   - the plugin is called when the parser has only recorded errors
     (section 14, pipeline);
   - GHC's serialiser for annotations fails on the types of the parsed
     tree (section 14, how a clause is stored);
   - no code runs to produce the macro table (section 14, pipeline);
   - without the dependency on the interface file a using module is
     stale, and with no change nothing is recompiled (section 14,
     recompilation);
   - `qualified` and `as` are kept when an import is rewritten to
     `import M ()` (section 11, warnings);
   - data constructors in patterns and classes in constraints resolve
     at a use in another package (section 11).

### 15.3 Set aside

- **Formatters and linters** do not run the plugin. They see valid
  Haskell, and the extension that section 2 requires, when it is given
  as a pragma, tells them that quotations are in use. A linter may flag the bare top-level lines or the `macro`
  clauses.
- **The features of section 13**, which include support for HLS and
  for macros at the GHCi prompt.


## 16. Packages

The project is meant to live in one repository that holds several
packages. This section records the intent; what each package contains
is deliberately left open.

- **A core package**, `macrame`, holds the plugin and a library of general macros
  that depend on nothing but `base`. Examples of what belongs there:
  the names of a record's fields as strings, applying a function to a
  list of arguments with `<*>` (the `apply` of section 9), and
  possibly more advanced tools such as walking two records in step.
- **Companion packages**, one per library they serve and named after
  it: `macrame-aeson`, `macrame-openapi3`, one for an optics library,
  and so on. Each depends on the
  core package and on its library, and provides the consumers of
  descriptions (section 9) for that library, such as `deriveToJSON`.
  A user depends only on the companions they need.

The shapes of descriptions (`Record`, `Sum`, the metadata tags) are a
convention between descriptions and consumers (section 9). For
consumers from different packages to work on the same description, the
core package is the natural place to document the shapes that the
companions agree on. Which shapes and tags those are is not specified
here.

The companion packages rely on the rule of section 11. A consumer in
`macrame-aeson` writes `object` and `.=` as its own module sees them,
and they mean the same wherever the macro is used: the user does not
have to import `Data.Aeson`, nor to import it under a particular
spelling.
