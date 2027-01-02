# Haskell Macros: Specification

**Status:** draft, version 1. The plugin implements it. Two feasibility
spikes came first (`spike/` and `spike-sorts/`). Statements marked
**(verified)** were checked on GHC 9.10.3 and 9.14.1, with a spike, by
parsing test files or with the plugin's tests; the first spike was also
run on 9.12.2 and 9.12.4, and a statement checked on other versions
names them. Unless it says otherwise, a "(verified)" on a piece of
syntax means that it parses. Section 15 lists what is still open.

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
arguments. A macro has a signature, which says what kind of syntax it
takes and produces:

```haskell
swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

x = expand swap (1, 'c')
-- is compiled as
x = ('c', 1)
```

There are three kinds of macro. The kind is determined by the form of
the body (section 3); in the simplest case it is also what the macro
produces:

- An *expression macro*, like `swap`, produces an expression.

- A *declaration macro* produces a list of top-level declarations:

  ```haskell
  counter :: Macro (Var -> Decls)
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
  pair :: Macro (Ty -> Ty)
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
  [`each` and `spread`](#repetition), and bind one new variable per
  element in a constructor pattern ([Fresh names](#fresh-names)).

A body can expand macros, including the one it belongs to, so a macro
can recurse over a list. An argument can be the expansion of another
macro, which is how the description of a type is shared between the
macros that generate code from it ([Descriptions](#descriptions)).
The description of a data type that already exists need not be
written again: the built-in macro `descOf` reads it from the
declaration
([The description of an existing type](#the-description-of-an-existing-type)).

**Sorts.** The types in a macro signature are called *sorts*
([Sorts](#sorts)). `Expr` is an expression, `Ty` a type, `Var` a
lowercase identifier, `(Expr, Expr)` a pair of expressions written out.
A sort describes syntax. It says nothing about the Haskell type of an
expression: there is no `Expr Bool`. GHC typechecks every expansion, so
sorts add no safety. They exist to report a misuse of a macro where it
is written, at the definition or at the arguments of a use, and not
deep inside an expansion; and to document the macro.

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
  `expand`: the plugin finds the uses without knowing what a name
  means. It resolves four kinds of name itself, at the top level of a
  module only: the name of a macro, the names of sorts, tags, and the
  type named after `descOf` (section 11). It cannot ask what any other
  name refers to; the names in generated code are resolved afterwards,
  each in the module where it was written (section 11).

**Non-goals.** Macros are deliberately weaker than Template Haskell:
no compile-time evaluation, no reification of instances or of imported
types, no access to the typechecker. A macro can read one thing
besides its arguments: a data declaration of the module being
compiled, through `descOf` (section 9). Sorts are deliberately weaker
than the types
of typed Template Haskell: they do not relate a macro to the types of
the code it generates.


## 2. Enabling

A module that defines or uses macros is compiled with the plugin, either
for a whole component (`ghc-options: -fplugin=Macrame`) or per file
(`{-# OPTIONS_GHC -fplugin=Macrame #-}`).

The plugin is loaded from the package `macrame`, so a component that
turns it on lists `macrame` among its dependencies, even if it only
uses macros of other packages **(verified)**.

A module compiled without the plugin can import a module that defines
macros. It sees each macro as a value of type `Macro …`, which it can
re-export and cannot expand (section 11).

In a module compiled with the plugin:

- **`macro` and `expand` are reserved.** Neither can be defined, bound
  as a variable, named in the import list of an import that is not
  qualified, as in `import M (expand)` or `import M as N (expand)`, or
  given to a macro as its name (`ReservedName`). A `hiding` list and
  the list of a qualified import may name them. `macro` cannot be used
  as an ordinary name either (`ReservedName`); `M.macro`, qualified, is
  allowed. `expand` written where an expression or a
  type goes always starts a use, and is an error of its own if it is
  not applied to a name (`MalformedExpand`, section 4). A function called
  `expand` that another module exports can still be used under a
  qualifier, as `M.expand`.
- **A parse error hides all macro diagnostics.** If GHC's parser
  rejects the module, the plugin does nothing and GHC reports the parse
  error alone.
- **Sorts are imported.** A module that defines a macro imports the
  sorts of its signature from `Macrame`, like any type. A module that
  only uses macros needs no import of sorts. The built-in macro
  `descOf` (section 9) is imported from `Macrame`, like any macro
  from its module.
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
- **Two more extensions may be needed.**
  A signature that uses the sort `:::` needs `TypeOperators`, as for
  any type operator; `GHC2021` includes it. A type written inside an
  expression with the keyword `type` (section 6) needs
  `ExplicitNamespaces` on GHC 9.10, where the parser records an error
  without it. `GHC2021` does not include that extension: it comes
  with `GHC2024`, or with `TypeOperators` or `TypeFamilies` when they
  are enabled by name **(verified on 9.10.3)**. GHC 9.12 and 9.14
  need nothing: there the keyword is checked by the renamer, which
  never sees a form that the plugin has read **(verified on 9.12.2,
  9.12.4 and 9.14.1 that the error comes from the renamer)**.


## 3. Defining a macro

A macro is defined by a signature and one or more *clauses*. A clause
is written as an equation of `macro`:

```haskell
Name :: Macro (Sort1 -> … -> Sortn -> Result)
macro Name Pat1 … Patn = Body
macro Name Pat1 … Patn = Body
  where
    Binding1
    …
```

```haskell
allOf :: Macro ([Expr] -> Expr)
macro allOf []       = True
macro allOf (g : gs) = g && expand allOf gs
```

Every top-level equation of `macro` is a macro definition and is
removed from the module. Clauses of different macros, with different
numbers of patterns, can follow each other directly **(verified: the
parser groups them into one binding and does not check arities)**.

### Clauses

- The name is an unqualified lowercase identifier, written without
  parentheses (`MalformedMacroHead`).
- All clauses of a macro have the same number of patterns, its *arity*
  (`MacroArityMismatch`). The arity can be zero: `macro answer = 42`.
- All clauses of a macro have the same kind (`MixedMacroKinds`). The
  kind is determined by the body, and constrains the result sort of
  the signature (`SortMismatch`):

  | Body | Kind | Result sort |
  |---|---|---|
  | Exactly a declaration quotation `[d\| … \|]` | Declaration macro | `Decls` |
  | Exactly a type quotation `[t\| … \|]` | Type macro | `Ty` |
  | Anything else | Expression macro | Any sort but `Decls` |

  The name "expression macro" is historical: such a macro produces an
  expression, a name, a string, a list, a description, or a type
  (section 6).
- All clauses of a macro are in one module and form one contiguous
  block (`DiscontiguousMacroClauses`). There are no open macros. Two
  separate blocks of clauses with one name are this error too: the
  plugin cannot tell a macro that was split from a name that was used
  twice, so a module cannot define two macros with the same name.
- A clause has one unguarded body (`MalformedMacroBody`). There are no
  guards: a guard would run code. Distinguish cases with patterns.
- The `where` part of a clause can only contain
  [name bindings](#7-name-bindings).
- A variable bound in the head and used nowhere in its clause, neither
  in the body, the qualifiers of its loops included, nor in the `where`
  part, is a warning (`UnusedMacroParameter`), unless its name starts
  with `_` or it occurs more than once in the head (a test, section 5).

### Signatures

Every macro has a signature. A macro without one is an error
(`MissingMacroSignature`).

```haskell
-- | Swap the components of a pair.
swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)
```

- **A signature is an ordinary Haskell signature**, and the sorts are
  ordinary types exported by `Macrame`. GHC checks the signature for
  scope: a misspelled sort is "not in scope". The plugin checks the
  kinds: a signature with wrong kinds, as `Macro Expr Expr`, or that
  leads to a cycle of type synonyms, is an error of the plugin
  (`MalformedSignature`; in a shape, `MalformedShape`). GHC would
  report these too, but only after it had typechecked the declarations
  around the uses of the macro, where it would also report the
  stand-ins (below). Haddock documents the macro with its signature
  and its comment **(verified)**.
- The signature of a macro with parameters is
  `Macro (S1 -> … -> Sn -> R)`, with one sort per pattern
  (`MacroArityMismatch`). A macro of arity 0 has the signature
  `Macro R`.
- The signature is in the module of the clauses, at its top level. It
  need not stand next to them.
- **A macro is a value.** The plugin removes the clauses and defines
  the name of the macro as a value of the type its signature gives,
  the *stub* of the macro. GHC imports and exports a macro like any
  value (section 11). A macro and a function therefore cannot have the
  same name in one module: GHC reports a duplicate definition.
- **Only a name with clauses is a macro.** What makes a name a macro
  is its `macro` clauses, recorded for its module (section 14), not
  its type. `Macrame` exports the type `Macro` without its constructor,
  so a module cannot build such a value without importing the internal
  module `Macrame.Internal.Sorts`. It can
  still bind one, as in `alias = swap` or `fake = undefined`. Such a
  binding is an ordinary value and not a macro: `expand alias` is an
  error (`UnknownMacro`), and so is `alias` passed by name, for a
  parameter of sort `Macro (…)`. A macro cannot be given a second
  name; write a macro that expands it. There is one exception to the
  rule: `descOf`, which `Macrame` exports, is a macro without clauses
  (section 9).
- GHC checks only that the names of a signature are in scope. Checking
  its kinds, the clauses and the uses against it is done by the
  plugin.
- **A signature that names something not in scope, or something
  ambiguous, is left to GHC.** The plugin reads signatures before GHC
  has resolved the module (section 11), so it meets the name first.
  It *suspends* the macro and reports nothing about it, so that GHC
  reports the name, with its usual suggestions, and the module does
  not compile:
  - The name can stand in the signature itself, or in a shape or a
    synonym of the module that the signature leads to, as `Feild` in
    `data Desc = Desc Feild`. Such a field is not a `MalformedShape`:
    what it is cannot be known.
  - The clauses of the macro are removed without being checked, and
    the signature and the stub are kept. The clauses get no
    diagnostic at all, not even for their form, until the signature
    is repaired.
  - A macro of the module whose clauses expand or name a suspended
    macro is suspended too, and so on.
  - An outermost use that involves a suspended macro, as its own
    macro, anywhere in its arguments, or passed by name, is neither
    checked nor expanded. It is replaced whole by a *stand-in* that
    lets the module reach GHC's renamer: a private value in an
    expression, a private type in a type, nothing for a line of
    declarations. The same goes for an outermost use that reads,
    through `descOf`, a declaration whose field type holds such a use
    (section 9).
  - A metadata tag whose type, declared in the module, names
    something not in scope or ambiguous has the same effect where it
    is written: in a clause it suspends the macro, and in a use it
    has the outermost use replaced.
  - Everything else in the module is checked and expanded as usual.
    If that reports an error of the plugin's own, compilation stops
    before the renamer, as after any such error, and GHC reports the
    name once that error is repaired.
  - With the name, GHC may report references to what a replaced use
    would have defined. They disappear with their cause.

  If GHC does resolve the name, the comparison of section 11 reports
  it (`ResolutionMismatch`): a stand-in is never compiled silently.
  The message says whether an expansion of the module defines the
  name. If one does, the name is a type that a macro generates, which
  cannot be a shape (section 9). If none does, the plugin's resolver
  was wrong, or the name is defined by something the plugin cannot
  see, such as a Template Haskell splice: a shape is declared in the
  source of a module or imported **(verified: fixtures with a stand-in
  in an expression, a type and a line, in every position where a use
  can stand, with a name not in scope and with an ambiguous one, with
  a type that a line of the module generates, named in a signature and
  in a shape, and with one that a splice an expansion generates
  defines, on the four compilers; GHC reports the name and, besides
  it, only references to the types a replaced line would have
  defined)**. Should GHC accept a module that still holds a stand-in,
  the plugin reports the stand-in after typechecking
  (`SuspendedUseCompiled`). GHC can run a splice before it reports the
  name that suspended the macro: when GHC resolves that name (a type
  that a line of the module generates), when the splice sits in a
  declaration of a type, a class or an instance, which GHC renames
  first, and for a typed splice or an annotation, which run while GHC
  typechecks. So, just before GHC runs a splice that holds a stand-in,
  the plugin reports the names that suspend macros and that stand, by
  the splice's position, in its declaration group or an earlier one, or
  all of them if there are none. A name for which GHC finds a definition
  the plugin did not see is reported as `ResolutionMismatch`, saying
  where the definition comes from; else a name the plugin found
  ambiguous is reported with the plugin's own message
  (`ResolutionMismatch`); a name GHC cannot resolve either gets GHC's
  own message. Compilation then stops, and the stand-in never runs
  **(verified on the four compilers: a stand-in in an expression and in
  a type, inside a splice of an instance declaration, a typed splice and
  an annotation, with a name not in scope, an ambiguous one, a field of
  a tag's shape, a type that a line of the module generates, also when
  its data constructor spelling is ambiguous, and one that a generated
  splice defines)**. One case is a known limit: if none of the names
  stands in the splice's group or an earlier one, a name of a later
  group is reported as GHC sees it at that point, not in scope, even
  when a splice between the two groups, written in the source or
  generated by an expansion, defines it: that splice has not run yet, so
  it cannot be known **(verified with a generated splice)**. A name
  written before a splice that an expansion generates is resolved with
  its whole segment in scope, while GHC's group sees only part of it: if
  only the plugin finds it ambiguous, the plugin reports it
  (`ResolutionMismatch`) before a splice that holds a stand-in runs, or
  else after typechecking, before any stand-in.

### Sorts

| Sort | Meaning |
|---|---|
| `Expr` | An expression. |
| `Ty` | A type. |
| `Var` | A lowercase identifier. Not an operator. |
| `Con` | An uppercase identifier. Not an operator. |
| `Str` | A string literal. |
| `Decls` | The result of a declaration macro. Allowed only as the result of a signature: of the macro itself, or of a `Macro (…)` that it takes. Anywhere else it is an error (`SortMismatch`). |
| `[S]`, `(S1, …, Sn)`, `()` | A list, a tuple or the unit written out, with parts of the given sorts. |
| `S1 ::: S2` | An annotated term `e :: T`, with `e` of sort `S1` and `T` of sort `S2`. |
| `Macro (S1 -> … -> R)` | The name of a macro with that signature. |
| A type declared with `data` or `newtype` | A *shape* (below). |
| A type variable | Any sort but `Decls`. The signature is polymorphic in it. |

Any other type in a signature is an error. Which one depends on what
the type is. A type constructor that names a `data` or `newtype`
declaration is taken as a shape, so one that breaks the rules of a
shape (below), such as `Int` or `Maybe Expr`, is `MalformedShape`.
Anything else is `MalformedSignature`: a class, a type family, a
`forall`, a context, a function arrow anywhere but at the top of a
`Macro (…)`, and a signature that is not a `Macro …`, as `m :: Expr`
or `m :: Int`.

`Expr`, `Ty`, `Var`, `Con` and `Str` are the *leaves*: what generated
code is made of. The other sorts are structure, which macros take apart
and build, and which never reaches the generated code as such
(section 6).

There is one more leaf, `Local`: the sort of a fresh name made by
`freshLocals` (section 7). It cannot be written in a signature, and
`Macrame` does not export it. So no macro takes or gives a fresh name
as such, and the name `Local` appears only in messages.

**A `Var` or a `Con` is an identifier, never an operator**, and can
be qualified. An operator is neither, with or without parentheses: `(+)`
and `(:|)` are expressions, of sort `Expr`, or types, of sort `Ty`,
and are a `SortMismatch` at a `Var` or a `Con`. A `Var` can therefore
always be written in backticks, and an unqualified one can always be
a binder, a field label or a part of a name expression (sections 6
and 7).

**Sorts are compared by equality.** There is no subsorting and no
conversion: a term of sort `[Expr]` is not accepted where an `Expr` is
required, nor a `Var` where a `Con` is. A type synonym stands for its
right side. A `spread` whose elements are expressions or types takes
the lists that the table of holes allows there (sections 6 and 7).
That is not a conversion: the list keeps its sort.

**A parameter of sort `[Expr]` and a parameter of sort `Expr` are
different things.** The first requires a list written out at the use,
and the macro can take it apart. The second accepts any expression, a
variable that holds a list included, and the macro can only test what
it looks like (section 5).

**Shapes.** The shape of a structured argument is declared as a data
type. Its constructors are the *tags*, and their fields are sorts:

```haskell
data RecordDesc = Record Con [Field]

user :: Macro RecordDesc
macro user = Record User [userName :: Text, userAge :: Int]
```

- A shape can be recursive, directly or through other shapes, as in
  `data Tree = Leaf Var | Node [Tree]`. A term is written out, so it
  is finite, and a recursive macro takes it apart. A description can
  thus contain descriptions.
- A `newtype` is a shape with one tag of one field.
- A shape is an ordinary data declaration. It is imported, exported
  and documented like any type, and can be declared in a module
  compiled without the plugin **(verified)**. A module cannot use a
  shape that it sees only through a `{-# SOURCE #-}` import whose boot
  file does not declare its constructors (`MalformedShape`).
- A tag is a data constructor, and a tag that is not declared cannot
  be used. A data type with several constructors is the only form of
  union.
- A shape is written with positional fields only. Record syntax, type
  parameters, strictness marks and contexts are not allowed in a data
  type that is used as a shape, nor are constructors in GADT syntax or
  with existential variables, and every field must be a sort. (A field
  of sort `Decls` is a `SortMismatch`, as `Decls` is anywhere but in a
  result.) A tag is a constructor named by an identifier, even one
  declared infix, as in ``data P = Var `Pair` Var``; in a term it is
  written in prefix form. A constructor that is an operator, as in
  `data P = Var :+ Var`, is not allowed, since an operator expression
  could never be read as a node (section 5). Any of these is
  `MalformedShape`. The error is reported where the type is used, in a
  signature, since the type can be declared in a module compiled
  without the plugin. The same rules hold for a data type that
  declares metadata tags (section 5).
- A term of a shape never reaches generated code: it exists to be
  matched by macros ([Descriptions](#descriptions)).

`Macrame` provides two definitions that repetition relies on
(section 7):

```haskell
type Field = Var ::: Ty

data Constr
  = PosCon Con [Ty]       -- a positional constructor
  | RecCon Con [Field]    -- a record constructor
```

It also provides the shape `DataDesc`, which is what the built-in
macro `descOf` gives (section 9):

```haskell
data DataDesc = DataDesc Con [Constr]
```

**Sort variables.** A lowercase type variable in a signature stands
for any sort but `Decls`:

```haskell
applyTo :: Macro (a -> Macro (a -> b) -> b)
macro applyTo x k = expand k x
```

Inside the definition, a term whose sort is a variable can only be
passed on. Section 4 says how a variable is determined at a use. A
sort variable never stands for `Decls`, so a macro whose result is a
variable is never a declaration macro in disguise: `applyTo` cannot be
given a macro that returns `Decls`.

### Bodies

- The body of an expression macro is any Haskell expression. What it
  means depends on the result sort (section 6): against `Expr` it is
  code, and against a shape it is a
  [description](#descriptions), which is only ever taken apart by
  other macros.
- The body of a declaration macro is a declaration quotation. It can
  contain anything a `[d| … |]` quotation can: data, newtype, type,
  class and instance declarations, signatures, bindings, fixity
  declarations, and [nested uses](#9-declaration-macros). `[d| |]` is
  allowed and expands to no declarations; it is the usual base case of
  a recursive declaration macro.
- The body of a type macro is a type quotation. It can contain any
  type.

A Template Haskell quotation is allowed in a macro only as the whole
body of a declaration or type macro. Any other quotation in a body is an
error (`QuotationInMacro`): `[| … |]`, `[e| … |]`, `[p| … |]`, a typed
quotation `[|| … ||]`, and a `[d| … |]` or `[t| … |]` that is only a
part of the body. So is a quotation in an argument of an `expand`. A
name quotation, `'f` or `''T`, is not a quotation in this sense: it is
allowed in a body and in an argument of an `expand`.

A body is read with the language extensions of the module that defines
the macro. For example, a `forall` in a body needs `ExplicitForAll`, or
an extension that implies it, in that module **(verified: without it
the parser rejects the body)**.

### Checking a clause

A clause of `m :: Macro (S1 -> … -> Sn -> R)` is checked when its
module is compiled, in five steps:

1. The patterns are read against `S1 … Sn`, which gives each variable
   a sort (section 5).
2. The name bindings of the `where` part and of the loops are checked,
   fresh bindings included (section 7).
3. The body is checked against `R` (section 6).
4. Each `expand` in the body is checked as a use of the macro it names
   (section 4).
5. The scope of each fresh list is checked (section 7).

A term that does not have the sort required of it is an error
(`SortMismatch`), reported with both sorts.

**When errors are reported.** An error that can be decided from a
definition alone is reported when the defining module is compiled, even
if the macro is never used. That covers the form of a clause and every
sort error in it. The one exception is a suspended macro, whose
clauses are not checked until its signature can be read
([Signatures](#signatures)). A sort error in the arguments of a use
is reported at the use. No sort error is reported during expansion; section 12 lists
the few errors that are. An error about the type named after `descOf`
is reported at the definition, at the use or during expansion,
depending on where the name is written (section 9).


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
  (`UnknownMacro` if it is not the name of a macro).
- The number of arguments is exactly the arity of the macro
  (`WrongNumberOfArguments`). To apply the result of an expansion to
  something, parenthesise the use: `(expand pick (f, g)) x`.
- `expand` must be applied to a name. Anything else is
  `MalformedExpand`: `expand` alone, in backticks, in an operator
  section, or followed by something that is not a name, a name in
  parentheses such as `expand (f)` included. This covers
  every `expand` written where an expression or a type goes, such as
  `map expand xs`. `ReservedName` (section 2) is for the places where a
  name is introduced.

**(Verified:** the form parses in expressions, as a top-level line and
in types, with unqualified and qualified names.**)**

### Checking a use

A use is checked against the signature of its macro before anything is
expanded.

**Arguments.** Each argument is checked against the sort of its
parameter (`SortMismatch`). Section 6 says how a written term is read
against a sort. An argument that is itself a use has the result sort
of its macro, which must be the sort of the parameter. There is one
exception: an argument at an `Expr` or a `Ty` is code, so a use that
stands alone there is a hole, and the first two rows of the table
below apply to it.

**The place of the use.** The result sort must be one that the place
of the use accepts (`SortMismatch`):

| Where the use stands | Its result sort must be |
|---|---|
| An expression | `Expr`, `Var`, `Con` or `Str` |
| A type | `Ty`, `Var` or `Con` |
| A top-level line of a module, a line of a declaration macro's body, or a line of a `[d\| … \|]` quotation | `Decls` |
| An argument of another `expand` | The sort of that parameter. At a parameter of sort `Expr` or `Ty`, as in the first two rows. |
| The list of a generator, the operand of a `spread` (section 7) | A list sort accepted there |
| A part of a structure that a body builds (section 6) | The sort of that part |

The first two rows are the rule for a hole in code (section 6): a use
in generated code or in the code of a module is a piece of that code.

- The kind of a macro does not restrict where it is used; only its
  result sort does. An expression macro that returns a `Ty` is used in
  a type. With `typeOf :: Macro ((Expr ::: Ty) -> Ty)` and
  `macro typeOf (_ :: t) = t`, the signature
  `x :: expand typeOf (userAge :: Int)` is `x :: Int`, and
  `y = expand typeOf (userAge :: Int)` is an error.
- A use whose result is a structure can stand only where that
  structure is expected. A description is used as an argument, from an
  expression or from a type:
  `x :: expand fieldTypeOf (expand user) userAge`. Written where an
  expression goes, as in `x = expand user`, it is an error.
- A body can expand a macro of another kind. An expression macro can
  build a list of types with a type macro:

  ```haskell
  fieldTypes :: Macro ([Field] -> [Ty])
  macro fieldTypes fields = each [ expand fieldType f | f <- fields ]
  ```

- A use of a declaration macro is a line of its own (section 9). It
  cannot be an argument, since no parameter has the sort `Decls`.

**Sort variables.** At a use of a macro whose signature has sort
variables, each variable is determined by the terms whose sort does
not depend on it: a variable of a clause, a use, and the name of a
macro at a position of the form `Macro (…)`. Such a term can be a
whole argument or a part of one, as an element of a list or a
component of a tuple. The rest of the arguments is then checked
against the variable. At a position whose sort is a bare variable, an
identifier determines nothing: it could be a `Var`, a `Con`, an
`Expr`, a `Ty` or the name of a macro, and is read against the sort
that the other terms determine. The operand of a `spread` in a list
determines a variable like any other term, with the sort of its
elements; what a `spread` accepts (section 7) is applied after that.
Where the operand is a `:` chain that ends in a variable or a use,
that tail determines, and the heads are checked against the sort of
its elements (section 7). Any other chain determines by its parts,
like a list.
A fresh name and a fresh list (section 7) determine nothing, like an
identifier, and are read against what the other terms determine,
which must be `Expr`. So a sort variable never stands for `Local`.
When several terms determine a
variable, the first one does, and the others are checked against it.
A sort variable that nothing determines is an error (`AmbiguousSort`),
and so is a variable that would be `Decls` (`SortMismatch`).

A macro that is passed by name has a signature without sort
variables, which must be equal to the sort of the parameter once the
variables of the receiving macro are determined. A polymorphic macro
cannot be passed by name (`SortMismatch`): the checker never has to
match one signature with variables against another (section 13).

```haskell
y = expand applyTo (1, 2) swap     -- y = (2, 1)
```

Here `swap` gives `a = (Expr, Expr)` and `b = Expr`; `(1, 2)` is then
checked against `(Expr, Expr)`, and the use stands in an expression,
which accepts `Expr`.

### Where uses are recognised

Uses are recognised in the source of the module and in code that
another macro generated. They do not depend on order: a module can use
a macro it defines further down. An `expand` in code that a Template
Haskell splice generates is not recognised, since splices run after
the plugin. An `expand` inside a quotation in ordinary code, as in
`[| expand swap (1, 2) |]`, is expanded like any other use. Its result
stays in the quotation. A line of a `[d| … |]` quotation counts as
defining names only inside that quotation, even if a splice later makes
them top-level. For `GeneratedNameMismatch` (section 11), a use inside
the quotation is judged against the lines of the module and of the
quotations around it; a use anywhere else only against the lines of
the module. Such a line never makes `UnknownType` say that a type is
generated (section 9).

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
pattern macros (section 13), and GHC's parser rejects it. Nor is one in
the text of a quasi-quote, which the parser keeps as a string.
**(Verified:** fixtures expand a use in each place of this list on
every supported GHC, show that a use in a quasi-quote is left as
written, and that GHC rejects one in the place of a pattern.**)**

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
   none matches, the use is an error (`NoMatchingMacroClause`); this
   can happen only for a macro whose clauses are judged incomplete
   (section 5).
3. Build the expansion from the clause
   ([Bodies and substitution](#6-bodies-and-substitution)).
4. Replace the use with the expansion.
5. Expand every `expand` in the expansion, by the same steps.

The built-in macro `descOf` has no clauses. For a use of it, steps 2
and 3 are replaced by reading the declaration of the type that its
argument names (section 9).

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
  allOf :: Macro ([Expr] -> Expr)
  macro allOf []       = True
  macro allOf (g : gs) = g && expand allOf gs

  ok = expand allOf [p, q]     -- ok = p && (q && True)
  ```

- To expand something only in some cases, write the `expand` in the
  bodies of the clauses concerned, not in an argument.

These steps work on *terms*: pieces of syntax that may mix what Haskell
keeps apart, such as a whole field with its metadata, or a
description. Every term has a sort. Only the leaves of a term reach
the result of an outermost use (section 6).

**Sorts are erasable once a module is read.** The signature of a
macro decides how its clauses and the arguments of its uses are read:
whether an uppercase word in a head is a variable or a tag, and
whether `[a, b]` is a list of two terms or one expression (sections 5
and 6). After that reading, expansion does not depend on sorts. Which
clause is selected, and what is substituted, is decided by the terms
alone.

### Macro names

- **The name after `expand` is a top-level value.** It is resolved in
  the module where it is written, among the values that module defines
  and imports, by Haskell's rules for names (section 11). It must be
  one value (`AmbiguousMacro`), and that value must be a macro
  (`UnknownMacro`).
- **Local variables play no part.** The name is looked up at the top
  level only: in `f swap = expand swap (1, 2)` the macro is expanded.
  A local variable with the name of a macro is reported by GHC's
  `-Wname-shadowing`.
- **A name written in a macro body** is resolved in the module that
  defines the macro, when that module is compiled. A body can
  therefore expand helper macros that its module does not export, and
  the user of a macro never has to import its helpers.
- **A macro variable can stand for the name.** In a body, the name
  after `expand` can be a head variable or a loop variable whose sort
  is `Macro (…)`. Its argument is the name of a macro with exactly
  that signature, optionally qualified, resolved in the module where
  it was written. A name passed this way is held to the rules of a
  name after `expand`: it must be one value (`AmbiguousMacro`) and a
  macro (`UnknownMacro`). A macro with another signature is a
  `SortMismatch`:

  ```haskell
  applyTo :: Macro (a -> Macro (a -> b) -> b)
  macro applyTo x k = expand k x

  y = expand applyTo (1, 2) swap     -- y = (2, 1)
  ```

  This is how a macro is passed to another macro: by name. A variable
  of the clause takes precedence over a macro with the same spelling.
- **The name of a macro cannot be computed.** A
  [placeholder](#7-name-bindings) cannot follow `expand`
  (`SortMismatch`): a built name has no signature to check the use
  against.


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

### Patterns and sorts

A pattern is read against the sort of its position: the sort of the
parameter, or of the part of it that the pattern stands for. The sort
says which patterns can be written there, what sorts their variables
get, and whether the pattern can fail. A pattern that its sort does not
allow is an error (`SortMismatch`).

At every sort:

| Pattern | Matches |
|---|---|
| `x` | Any term. Binds `x` to it, with the sort of the position. |
| `_` | Any term. Binds nothing. |
| `x@p` | A term that `p` matches. Binds `x` to the whole term. |
| `p :@ q` | A term that `p` matches and that carries a piece of metadata that `q` matches. A test. See [Metadata](#metadata). |

At a structured sort, a pattern takes the structure apart. The
structure is known to be there, so the pattern cannot fail for any
other reason than the length of a list or the tag of a node:

| Sort | Pattern | Matches |
|---|---|---|
| `[S]` | `[p1, …, pn]`, `[]` | A list of exactly `n` elements. Each `pi` is read against `S`. |
| `[S]` | `p : ps` | A non-empty list. `p` is read against `S`, and `ps` against `[S]`. |
| `(S1, …, Sn)`, `()` | `(p1, …, pn)`, `()` | Always. Each `pi` is read against `Si`. |
| `S1 ::: S2` | `(p :: t)` | Always. `p` is read against `S1`. `t` is a lowercase variable or `_`, even if `S2` is `Con`, and is bound to the right side, with the sort `S2`. |
| A shape | `Tag p1 … pn`, `Tag` | A node with that tag. `Tag` must be a constructor of the shape, and each `pi` is read against the sort of its field. |
| `Con` | An uppercase word, `T` | Always. Binds the variable `T` (section 7). Not on the right of `::`, where only a lowercase variable can be written (below). |

At a leaf sort other than `Con`, at `Macro (…)` and at a sort variable,
only the patterns of the first table can be written, with one
exception each for `Str`, `Expr` and `Ty`: a pattern there is a *test*
on what the term looks like.

| Sort | Pattern | Matches |
|---|---|---|
| `Str` | `"s"` | The same string literal. |
| `Expr` | A literal: `1`, `-1`, `2.5`, `'c'`, `"s"` | The same literal, compared as it is written: `0x10` does not match `16`, and `1.0` does not match `1`. |
| `Expr` | `C p1 … pn`, `C` | An application of the constructor `C`, written the same way, to exactly `n` arguments. Each `pi` is read against `Expr`. |
| `Expr` | `(p1, …, pn)`, `()` | A tuple expression of the same size. Tuple sections do not match. Each `pi` is read against `Expr`. |
| `Expr` | `[p1, …, pn]`, `[]`, `p : ps` | A list expression written out, as for `[Expr]`. Each `pi` and `p` is read against `Expr`, and `ps` against `[Expr]`: the tail is a list of terms, no longer one expression. |
| `Expr` | `(p :: t)` | An expression with a type annotation. `p` is read against `Expr`, and `t`, a lowercase variable or `_`, is bound to the type, with the sort `Ty`. |
| `Ty` | `T p1 … pn`, `T`, a tuple, a list (`[p1, …, pn]`, `[]`, `p : ps`), a literal, `(p :: k)` | The corresponding type (section 10). The parts are read against `Ty`, except the tail `ps` of a list pattern `p : ps`, which is read against `[Ty]`, as at `Expr`. |

```haskell
total :: Macro (Expr -> Expr)
macro total []       = 0
macro total (x : xs) = x + expand total [spread xs]
macro total e        = sum e          -- not a list written out
```

Here the argument is code, and the first two clauses test whether it
happens to be a list written out. In the second clause `xs` has the
sort `[Expr]`, and `total` takes an `Expr`: the tail is made into a
list expression again with `[spread xs]` (section 7). Compare `allOf` (section 3), whose
parameter has the sort `[Expr]`: there the list is required at the
use, `expand allOf xs` with a variable `xs` is rejected where it is
written, and no third clause is needed.

Rules:

- **Lists.** A list literal `[e1, …, en]` and a chain `e1 : … : en : []`
  are the same term. A pattern `[a, b]` matches the argument `x : [y]`,
  and `(g : gs)` matches `[p, q, r]`, binding `gs` to `[q, r]`.
  A string literal is not a list. At an `Expr` or a `Ty`, a chain is
  a list written out only if its last tail is `[]` or a list in
  brackets:
  `x : rest`, with any other tail, is not, and no list pattern
  matches it. Otherwise `ps` in `p : ps` would not be a list of terms.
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

  Every other operator expression is *opaque*: it is an `Expr` that no
  test matches. That includes a chain that
  mixes `:` with another operator, such as `p && q : rest`, since the
  plugin cannot know how it groups; write `(a + b) : c` to have a cons.
  At an `Expr` or a `Ty`, a `:` chain whose last tail is neither `[]`
  nor a list in brackets, such as `x : rest`, is opaque as well
  (above).
  (A chain that mixes `:@` with another operator is not opaque but an
  error: see [Metadata](#metadata).)
  `1 + 1` does not match the pattern `2`, and no pattern can take
  `a + b` apart. Operators other than `:` and `:@` are not allowed in a
  head (`MalformedMacroHead`).
- **Tags are constructors; other names are compared as written.** The
  tag of a pattern at a shape, and a metadata tag, is resolved to a
  data constructor in the module where it is written, and matches a
  tag that was resolved to the same constructor (section 11). A test
  at `Expr` or `Ty` compares names as written: the pattern `Just x`
  does not match the argument `Data.Maybe.Just 1`, and the other way
  round. What such a name refers to plays no part in matching.
- **Repeated variables.** A variable that occurs twice in one head
  matches only arguments that are identical terms: the same syntax, up
  to source locations and ignored parentheses. A repeated variable is
  therefore a test, at any sort: it can fail. Two literals are
  identical if they are written the same way, as for a literal
  pattern. Two identifiers are
  identical if they have the same spelling and were written in the same
  module. A name built by a name binding is identical to an
  identifier of the same spelling written in the using module, where
  it is resolved (section 11). A fresh name, made by the
  hygiene rule or by `freshLocals` (section 7), is identical only to
  itself. Two tags are identical if
  they are the same constructor. Opaque
  terms are identical only to the same syntax. The two positions of a
  repeated variable must have the same sort (`SortMismatch`).
- **Typed arguments.** `e :: T` is the way to pass a type next to a
  name: `[userName :: Text, userAge :: Int]` is a list of two such
  arguments, of sort `[Var ::: Ty]`. The type is parsed as a type, so
  every type the using module's extensions allow can be written,
  function types included **(verified)**.
- **The right side of `::` in a pattern is a variable or `_`.** GHC
  parses it as a type, and this version reads no pattern from type
  syntax (section 13), so nothing else can be written there: in
  `(p :: t)`, at a sort `S1 ::: S2` and in the tests
  at `Expr` and `Ty`, `t` is a lowercase variable or `_`
  (`SortMismatch` otherwise). `(f :: Maybe t)` is not a pattern, and
  at an `S2` of `Con` the variable is lowercase. To take the right
  side apart or to test it, bind it and pass it to a macro whose
  parameter has its sort, where every pattern can be written.
- Other pattern forms (records, bang and lazy patterns, view patterns,
  or-patterns) are not allowed in a head (`MalformedMacroHead`).

### Exhaustiveness

The clauses of a macro should cover every argument that its signature
allows. Clauses that do not are a warning (`IncompleteMacroClauses`,
governed by `-Wincomplete-patterns`), as incomplete patterns are in
Haskell.

- At a structured sort, the clauses cover a list if they cover every
  length, and a shape if they cover every constructor.
- A test at `Str`, `Expr` or `Ty` covers nothing by itself: a clause
  with a variable or `_` in that position must follow.
- A clause with a `:@` pattern is ignored in the judgement.
  Absence of metadata is expressed by a later clause without it.
- A clause with a repeated variable is ignored too:
  `macro same x x = True` alone does not cover `expand same a b`.

A use that no clause matches is `NoMatchingMacroClause`. It can occur
only for a macro whose clauses are judged incomplete, even if the
warning is turned off. A consumer can thus support some constructors
of a shape and leave the others out, at the price of the warning.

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
parser :: Macro (Field -> Expr)
macro parser (f :@ Optional :: _) = optionalField f
macro parser (f :: _)             = requiredField f
```

**Metadata tags are declared**, as the constructors of a data type,
like the tags of a shape (section 3):

```haskell
data FieldMeta
  = Optional
  | Key Str
  | Default Expr
```

A library documents the tags it understands by exporting such a type.
The type need not be mentioned in any signature: metadata is not part
of a sort. It follows all the rules of a shape (section 3), among
them positional fields that are sorts and no type parameters. A tag
of a type that breaks them, such as `Just`, is an error where the tag
is written (`MalformedShape`).

**Syntax.** `e :@ m1 :@ … :@ mn` is the term `e` with the metadata
`m1`, …, `mn`. Each `mi` is a tag, alone or applied to its fields:
`Optional`, `Key "age"`, `Default (-1)`.

- Anything else on the right of `:@` is an error (`MalformedMetadata`),
  in a head, in a body and in an argument: a variable, `_`, a literal,
  a tuple, as in `x :@ y` or `x :@ 3`.
- Every tag after `:@` must be a data constructor in scope where it is
  written: in a head, in a body and in the arguments of a use
  (`UnknownTag`, or `AmbiguousTag` if two constructors of that name
  are in scope). A misspelled tag is thus reported where it is
  written. Its fields are checked against the sorts the constructor
  declares (`SortMismatch`).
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
  applications would be erased. A module compiled with the plugin gets a
  warning (`MetadataOperatorInScope`) if it defines an operator `:@`, as
  a constructor or as a type, or if one of its imports brings one into
  scope without a qualifier. An import that hides it, leaves it out of
  its list or is qualified gives no warning. The warning is given after
  GHC renames the module, so it is missing when the module fails: with
  an error of the plugin, which stops the module before renaming, or
  with an error that GHC reports later, such as a type error. A module
  that needs such an import and uses the operator only outside macros
  can switch the warning off (section 12).

**Matching.**

- *A pattern `p :@ q1 :@ … :@ qn`* matches a term if `p` matches the
  term, and every `qi` matches one of the term's pieces of metadata.
  The order of the metadata does not matter, and the term may carry
  more than the pattern asks for. Each `qi` is matched on its own
  against the pieces in source order and takes the first one it
  matches; two `qi` can take the same piece, and no other piece is
  tried if a later part of the head then fails. A `qi` is a tag
  applied to patterns, each read against the sort of its field, so it
  can bind variables: `f :@ Default d` binds `d`, an `Expr`. A `qi`
  cannot be a bare variable or `_` (`MalformedMetadata`).
- *Metadata is transparent.* A pattern that does not mention `:@`
  matches a term whatever metadata it carries: the pattern `(x, y)`
  matches `(1, 2) :@ Tag`, and a list pattern matches a decorated list,
  as a generator accepts one (section 7). The metadata of a list belongs to
  that list and not to its parts: `(g : gs)` matched against
  `[a, b] :@ Tag` binds `gs` to `[b]`. A consumer that knows nothing
  about a tag therefore keeps working when a description starts using
  it. Metadata does not change the sort of a term.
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
another.


## 6. Bodies and substitution

The expansion of a use is built from the body of the selected clause:

1. Rename the local binders of the body
   ([Hygiene](#hygiene-of-local-binders)). This is done on the body as
   it was written, before anything from an argument enters it, so the
   renaming can never touch a name that came from the use.
2. Evaluate the [name bindings](#7-name-bindings) of the clause's
   `where` part, fresh bindings included.
3. Fill the body in. Each head variable is replaced with the argument
   it was bound to and each placeholder with its name, or with its
   names for a fresh list; the loops
   are run, each copy receiving its element and the values of the
   loop's own `let` bindings, which are evaluated for that element; and
   the spreads are applied ([Repetition](#repetition)). An `expand` whose expansion is
   needed for this, as the list of a generator or the operand of a
   `spread`, is expanded as soon as its own arguments are filled in.

A local binder that the body passes to another macro, as `o` in
`\o -> … expand parseField T o f …` (section 9), is passed under its
fresh name, as an `Expr`.

### Reading a term against a sort

A body is checked against the result sort of its macro, and an
argument against the sort of its parameter, by the same rule. The sort
says how the written term is read.

| Sort | The term must be |
|---|---|
| `[S]` | A list written out, a `:` chain ending in a term of sort `[S]`, or a comprehension `each [ e \| … ]` (section 7). Each element is read against `S`. An element can be `spread xs`, with `xs` of sort `[S]`; at `[Expr]` and `[Ty]`, with `xs` of any sort that a `spread` in code takes (section 7). |
| `(S1, …, Sn)`, `()` | A tuple of that size, each component read against its sort. |
| `S1 ::: S2` | An annotated term `e :: T`, with `e` read against `S1` and `T` against `S2`. |
| A shape | A tag of that shape applied to its fields, each read against its sort. |
| `Expr` | *Code*: any expression (below). |
| `Ty` | Code: any type. Inside an expression, an identifier or a `type` form ([below](#expressions-and-types)). |
| `Decls` | Code: a declaration quotation. |
| `Var`, `Con` | An identifier of that case. |
| `Str` | A string literal. |
| `Macro sig` | The name of a macro with exactly that signature, which has no sort variables of its own (section 4). A macro with another signature is a `SortMismatch`; a name that is not a macro is `UnknownMacro`, and an ambiguous one `AmbiguousMacro`, as after `expand`. |
| A sort variable | In the clauses of the macro whose signature has the variable: only a variable or an `expand`, as below. At a use, the variable has been determined (section 4), and the term is read against the sort it stands for. |

At every sort but `Expr` and `Ty`, the term can also be a variable or
a placeholder of exactly that sort, or an `expand` whose macro has
exactly that result sort. At `Expr` and `Ty` the term is code, and a
variable, a placeholder or an `expand` that stands alone is a hole of
that code like any other ([Holes](#holes)): with `f` of sort `Var`,
`expand double f` is accepted as `expand double (id f)` is. Anything
else is an error (`SortMismatch`).

A local binder of the body ([Hygiene](#hygiene-of-local-binders)) is
accepted only at `Expr`. At any other sort, a `Macro sig` included, it
is a `SortMismatch`, whatever else its name could mean. A fresh name
made by `freshLocals` (section 7) is treated the same way. A loop
variable of sort `Local` holds one. A fresh list is neither an
argument nor a body: it is not an `[Expr]`, and is passed as
`[spread xs]`.

The same syntax is therefore structure or code, depending on the sort,
which is always known:

- `[a, b]` is a list of two terms against `[Expr]`, and one list
  expression against `Expr`. The same holds for a comprehension.
- `Record T fields` is a description against the shape `RecordDesc`,
  and the application of a constructor against `Expr`.

### Holes

In code, each head variable, loop variable, placeholder and `expand`
is a *hole*. The position of a hole decides which sorts it can have:

| Position in code | The hole must be |
|---|---|
| Expression | `Expr`, `Var`, `Con`, `Str` or `Local` |
| Type (`… :: ty`, a field type, an instance head) | `Ty`, `Var` or `Con` |
| A binder (`name = …`, `name :: …`, `\name -> …`), a pattern variable, a record field label, a variable in backticks, a type variable where it is bound (`data Box a`, `class C a`, `forall a.`) | `Var` |
| Where Haskell requires an uppercase word: the name in `data T`, a constructor in a pattern or with record braces | `Con`, written as an uppercase variable or placeholder (section 7) |
| A literal in a pattern | `Str` |
| The name after `expand` | `Macro sig` |
| The list of a generator, the operand of a `spread` | A list sort (section 7) |
| The operand of a `Spread` in a constructor pattern | `[Local]` (section 7) |

A hole of any other sort is an error (`SortMismatch`).

```haskell
def :: Macro (Var -> Ty -> Expr -> Decls)
macro def name ty val = [d|
    name :: ty
    name = val
  |]

expand def limit Int (2 * 21)
-- is compiled as
limit :: Int
limit = 2 * 21
```

- **Only leaves are holes.** A term whose sort is a structure never
  stands in code by itself. A list is put into code with `spread`
  (section 7): `[spread xs]`, `f (spread xs)`. A tuple or an annotated
  term is taken apart by a pattern, and its parts are used. A term of
  a shape never reaches code.
- **An argument in a binding position must be unqualified**
  (`ArgumentNotAName`). `Var` and `Con` admit a qualified name such as
  `M.x`, which can be referred to and cannot be defined. This is one
  of the few errors reported during expansion (section 12). The
  constructors and record fields that a `spread` declares (section 7)
  are in a binding position too.
- A local binder of the body is not a hole. Where it is passed to
  another macro, it is an `Expr` and is accepted at no other sort
  (above), so its fresh name is never used to define or name anything.
- A fresh name made by `freshLocals` (section 7) stands only in an
  expression, as a variable. It cannot be written as a binder, a
  pattern variable, a field or a type. Only a `Spread`, in a local
  pattern, binds it.
- A lowercase variable in a type position of a body looks like a type
  variable, and is replaced by the whole term it is bound to. An
  uppercase variable there is replaced by its name.

### Expressions and types

`Expr` and `Ty` each have their own syntax, and there is no conversion
between them. Everything else is neutral: an identifier, a string
literal, a list, a tuple, an annotated term and a node of a shape are
the same term whether they are written where an expression goes or
where a type goes, by the correspondence of
[section 10](#arguments-written-as-types).

The parser decides how an argument is written: inside an expression,
everything is parsed as an expression. A type is written there with
the keyword `type`, GHC's own form for a type inside a term
**(verified: it parses, as an argument and inside a list)**:

```haskell
expand def limit (type (Maybe Int)) Nothing

arrows :: Macro SumDesc
macro arrows = Sum Shape [PosCon Arrow [type (Int -> Int)]]
```

- **At a `Ty`, a term written in an expression** is an identifier, a
  hole or a `type` form, and nothing else: `expand def limit Int 42` needs no
  keyword, and `Maybe Int` without it is an error (`SortMismatch`).
  Everything after the keyword is parsed as a type, so any type can be
  written, function types included. The right side of an annotation
  `e :: T` is already parsed as a type and needs no keyword.
- **At an `Expr`, a term written in a type** is an identifier, a hole
  or a literal that parses in a type: a string, a character or a
  natural number. A use that stands inside a type cannot pass any
  other expression.
- On GHC 9.10 the keyword needs `ExplicitNamespaces` (section 2).

A sorted term does not remember how it was written: a `Var` or a `Con`
taken from a type can be used in an expression, and the other way
round.

### What substitution reaches

**Metadata is dropped when a term is used as a name.** In a name
expression (section 7) and in a binding position, the metadata of the
argument plays no part: `capitalize f` and `f = …` work the same
whether or not `f`'s argument was decorated. Everywhere else it stays
on the term until it is erased (section 5).

**Substitution never descends into an argument.** A head variable or a
placeholder that happens to occur inside an argument is left alone. The
same goes for the words `each` and `spread` (section 7): they are
constructs only where a clause writes them. In an argument that came
from ordinary code they are ordinary names, and stay so after the
argument is copied into a body.

**Names stored as text are not substituted.** Substitution works on
identifiers. In `r.field` (record dot syntax) and `#field` (a label),
GHC stores the name as a piece of text, and a head variable or
placeholder written there is not replaced. Use `field r`. A head
variable or placeholder written only there is unused, and reported as
such (`UnusedMacroParameter`), unless it is repeated in the head
(section 3).

Everywhere else, substitution reaches every identifier of a body. That
includes the names in pragmas, such as `{-# INLINE name #-}` and
`{-# SPECIALISE name :: ty #-}` in a declaration body, where `name`
can be a head variable or a placeholder **(verified: the name of an
`INLINE`, `NOINLINE`, `SPECIALISE`, `DEPRECATED` or `WARNING` pragma in
a declaration body)**. Free text is not reached: the message of a
`DEPRECATED` or `WARNING` pragma, and the content of a quasi-quote
**(verified for the messages of `DEPRECATED` and `WARNING`, a name
written in quotes included)**.

### Parentheses

Every substituted argument and every expansion is treated as a single
term, as if it were parenthesised. Fixity resolution, which runs after
expansion, can never regroup the inside of an argument with the
operators around it:

```haskell
double :: Macro (Expr -> Expr)
macro double x = x * 2

y = expand double (a + 1)     -- y = (a + 1) * 2
```

### Hygiene of local binders

A *local binder* of a body is a variable that the body binds inside an
expression or a function definition: a lambda or function parameter, a
variable of a `case` alternative, a `do` or comprehension binding, a
variable of a pattern guard, a name defined by a `let` or by the `where` block of a function.

The following are never local binders:

- head variables, placeholders and loop variables;
- the names a declaration body defines at its top level, and the
  methods defined in its class and instance bodies. Defining them is
  the purpose of the macro;
- record fields.

Each local binder is renamed to a fresh name, which cannot be written
in source code, together with the occurrences that refer to it. Fresh
names start with an underscore ([Warnings](#warnings)). A fresh name
is spelled `_name%n`: the binder as written, then a number that is
unique within the expansion of one outermost use. Renaming follows
Haskell's scoping rules, which depend only on the syntax of the body.
An occurrence of the same spelling outside the binder's scope is a
different name and is left alone.

```haskell
twice :: Macro (Expr -> Expr)
macro twice x = let y = x in y + y

z = expand twice (y + 1)    -- the body's y cannot capture the user's y
```

```haskell
mk :: Macro Decls
macro mk = [d|
    data T = T { name :: String }
    mkT name = T { name = name }
  |]
-- the parameter `name` and its use on the right of `=` are renamed;
-- the field `name` is not
```

- A record pun (`T { name }`) stands for `T { name = name }` and is
  treated that way.
- Some forms bind or use variables the plugin cannot see: a record
  wildcard (`T {..}`), arrow notation (`proc`), a quasi-quote and a
  Template Haskell splice. The local binders in scope where such a
  form is written keep their names, and so do their occurrences, so a
  body gets no protection for those variables. The other binders of
  the body are renamed as usual, including those inside an `expand`
  written under the form. A binder that the body uses as a type, as a
  required type argument, keeps its name too.
- The rule does not rename the variables bound in a pattern synonym
  declaration, those of a lambda or a `let` in it included, so a body
  gets no protection for them. In
  `pattern P x <- C x where P x = f x e`, with `e` a head variable, an
  `x` in its argument is captured. The binders inside an `expand`
  written in the declaration are renamed as usual **(verified:
  fixture)**. These variables are still local: inside its scope, such a
  variable is never taken for a top-level or imported name of the
  defining module. Since they keep their names, they can also be passed
  as a `Var` **(verified: fixture)**.
- Type variables are not renamed in this version.
- An identifier written in a type position is a type variable, never a
  local binder.
- The names of a fresh list (section 7) are fresh already. They take
  their numbers from the same counter and are spelled the same way,
  `_xs%n`, with the placeholder as written. The other binders of the
  pattern, as `a` in `C a (Spread xs)`, are renamed as usual. The forms above that make a
  local binder keep its name have no effect on a fresh list, which
  cannot be bound or read inside arrow notation or a splice.

This rule protects the user's variables from the macro's binders. The
macro's own names are protected from the user's scope by another rule:
they are resolved where the macro is defined
([Names and modules](#11-names-and-modules)).


## 7. Name bindings

A clause has two kinds of name. A *variable*, bound in the head or in
a loop, is a name that was written at the use. A *placeholder*, bound
in the `where` part or in a loop, is a name that the macro builds, or
a list of fresh names ([Fresh names](#fresh-names)).

### Uppercase variables

Haskell requires an uppercase word in some places: the name in
`data T`, a constructor with record braces, a constructor in a
pattern. A pattern variable is lowercase, so a variable for those
places has a form of its own: in a head or a generator, an uppercase
word at a position of sort `Con` is a variable. The one position
where it cannot be written is the right side of `::`, which takes a
lowercase variable (section 5).

```haskell
record :: Macro (RecordDesc -> Decls)
macro record (Record T fields) = [d|
    data T = T { spread :: expand recordFields fields }
      deriving (Show, Eq)
  |]
```

- `Record` is a tag, because its position has the shape `RecordDesc`;
  `T` is a variable, because the first field of `Record` is a `Con`.
  The declaration of the shape says which is which.
- An uppercase variable can be used as a type constructor and as a
  data constructor in the same body, as in `data T = T { … }`, and
  wherever a `Con` hole can stand (section 6).
- A lowercase variable can be bound at a `Con` position too. It can be
  used in an expression, in a type and in a name expression, and
  cannot be written where Haskell requires an uppercase word.
- An as-pattern cannot name its whole with an uppercase word: `T@p`
  does not parse.
- A particular constructor name cannot be matched at a `Con` position,
  where an uppercase word always binds. Use a shape, or an `Expr`
  parameter with a test (section 5).

A variable, of either case, is the identifier that was written at the
use: it keeps the module where it was written and what it refers to
there (section 11).

### Built names

Haskell has no syntax for an identifier made of parts. A clause
declares such identifiers in its `where` part, as *name bindings*:

```haskell
accessors :: Macro (Var -> Var -> Decls)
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

A name binding has the form `Placeholder = NameExpr`. A fresh
binding, `xs = freshLocals list`, has rules of its own
([Fresh names](#fresh-names)).

- The *placeholder* is an identifier. An uppercase placeholder has the
  sort `Con` and a lowercase one the sort `Var`. In the body it stands
  for the built name wherever it occurs as an identifier: as a
  variable, a binder, a field, a data constructor, a type constructor
  or a class. An uppercase placeholder such as `Name` can be used as a
  type constructor and as a data constructor in the same body, as in
  `newtype Name = Name Int`.
- A *name expression* is built from:

  | Form | Value |
  |---|---|
  | `"text"` | The text. |
  | `x`, a head variable or a loop variable | The identifier or the string literal it is bound to. Its sort must be `Var`, `Con` or `Str` (`SortMismatch`), and an identifier must be unqualified (`ArgumentNotAName`). |
  | `p`, another placeholder in scope, a string placeholder included | Its value. A fresh list is not allowed (`SortMismatch`). In the `where` part, the placeholders in scope are the others of the same `where`. In a `let` of a loop, they are those of the `where` part and of the `let` qualifiers before it. Bindings cannot be cyclic. |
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
- The value of a name expression is a piece of text, and text has no
  sort. It is checked only
  where the placeholder is used as an identifier in the body: there it
  must be a valid Haskell identifier, not a reserved word, and of the
  same class as the placeholder, uppercase for an uppercase placeholder
  and lowercase for a lowercase one (`MalformedMacroName`). A valid
  identifier is a letter or `_` followed by letters, digits, `_` and
  `'`; `#`, which needs `MagicHash`, is not allowed. The reserved words
  are `case`, `class`, `data`, `default`, `deriving`, `do`, `else`,
  `foreign`, `if`, `import`, `in`, `infix`, `infixl`, `infixr`,
  `instance`, `let`, `module`, `newtype`, `of`, `then`, `type`,
  `where`, `forall`, `_`, `macro` and `expand`. `macro` and
  `expand` count as reserved words here: the name lands in a module
  where both are reserved (section 2). `each` and `spread` do not: they
  are constructs only where a clause writes them (section 6), so a
  built `each` is an ordinary identifier. A
  placeholder used only inside other bindings can hold any text, such
  as `type`. The placeholder's own spelling is otherwise irrelevant; it
  never appears in the expansion.
- A placeholder cannot have the name of a head variable, or of a loop
  variable or another placeholder in scope (`MalformedNameBinding`).
  Two loops of one clause, neither inside the other, can bind the same
  name, as `getters` does below. A placeholder or a loop variable used
  nowhere in its clause, neither in the body, the qualifiers of its
  loops included, nor in another binding, is a warning
  (`UnusedMacroParameter`), unless its name starts with `_`.
- Name bindings are evaluated at each expansion, after the clause is
  selected. Their errors (`NamePrefixMismatch`, `MalformedMacroName`,
  `ArgumentNotAName`) are among the few reported during expansion
  (section 12).
- **A built name is resolved in the using module** (section 11),
  whatever it was built from. That holds for a binding to a single
  variable too: `P = x` builds a name with the spelling of `x`, and
  loses what `x` referred to. To put an argument where an uppercase
  word is required without changing what it means, bind it with an
  uppercase variable.
- A placeholder cannot be passed where a `Macro (…)` is expected, and
  cannot follow `expand` (section 4).

**String bindings.** A binding of the form `placeholder = show NameExpr`
makes a *string placeholder*, of sort `Str`. In the body it stands for
a string literal holding the computed text, not for an identifier. The
placeholder is lowercase. The text need not be a valid identifier.

```haskell
labelled :: Macro (Var -> Expr)
macro labelled field = (label, field)
  where label = show (dropPrefix "user" field)

d = expand labelled userName    -- d = ("Name", userName)
```

`show` is allowed only at the top of a binding. A string placeholder
cannot be uppercase (`MalformedNameBinding`). In another name
expression it stands for its text, like a variable of sort `Str`.
As a `Str`, it can stand in an expression
and as a literal in a pattern, and nowhere an identifier is required
(`SortMismatch`).

Name bindings work the same way in every kind of macro:

```haskell
getter :: Macro (Var -> Var)
macro getter field = getField
  where getField = "get" ++ capitalize field

n = (expand getter size) config     -- n = getSize config
```

### Fresh names

The pattern `Rect a b` needs one new name per field. A *fresh binding*
makes them. It is one more form of name binding, in the `where` part
of a clause and in a `let` qualifier of a loop ([Loops](#loops)):

```haskell
xs = freshLocals list
```

`xs` is a *fresh list*: one fresh name per element of `list`. A
`Spread` in a constructor pattern binds the names
([Spreading](#spreading)):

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

`x1` and `x2` stand for fresh names, spelled as section 6 says.
Section 9 has the whole macro. All of it is implemented, and this
example is a fixture **(verified: fixtures)**.

This first version is small on purpose. A fresh name stays in the
clause that makes it, `Spread` binds only in the arguments of a
constructor pattern, and `freshLocals` gives names only, not names
paired with the elements. Section 13 lists what is left out.

- `list` is a head variable or a loop variable of a list sort `[S]`.
  Parentheses around it are ignored. Only its length is read. A
  variable of another sort is `SortMismatch`. Anything else is
  `MalformedNameBinding`: a placeholder, another fresh list included, a
  list written out, an `expand`, an `each [ … ]`. The `where` part holds
  no terms, and this keeps it so.
- `xs` is a placeholder. It is lowercase (`MalformedNameBinding`
  otherwise). It follows the rules of every placeholder: it cannot
  have the name of a variable or of another placeholder in scope, and
  one that is used nowhere is `UnusedMacroParameter`.
- An empty list gives an empty list.
- `freshLocals` is plural, since it gives a list. It is not a Haskell
  function. Like `show`, it is allowed
  only at the top of a binding, applied to one operand, and needs no
  import (`MalformedNameBinding` otherwise).
- Two bindings are two fresh lists, even with the same name, as in
  the `let`s of two loops that are not inside each other.
- The binding is evaluated at each expansion, with the other name
  bindings (section 6). In a `let` of a loop it is evaluated once per
  element, so each copy gets names of its own.

**The sort.** A fresh name has the sort `Local`, a leaf that cannot be
written in a signature (section 3). A fresh list has the sort
`[Local]`.

**What a fresh list can do.** Three things, and nothing else
(`SortMismatch`). In particular it cannot be used in a name
expression.

- Be the operand of a `Spread` in a pattern, which binds its names.
- Be the list of a generator, `x <- xs`. The pattern is one that a
  leaf sort allows and that cannot fail: a variable, `_` or an
  as-pattern of those. The loop variable `x` has the sort `Local`. The
  list is the placeholder itself: a `:` chain that ends in a fresh
  list, as `y : xs`, is a `SortMismatch`.
- Be the operand of a `spread` whose elements are expressions, which
  puts its names there as variables: `C (spread xs)` in code,
  `[spread xs]` in a list read against `[Expr]`. Here too the list is
  the placeholder itself: `spread (y : xs)` is a `SortMismatch`. Write
  `[y, spread xs]`.

The last two *read* the list.

**What a fresh name can do.** One thing: stand in an expression, as a
variable (section 6). It cannot be a binder, a pattern variable, a
field, a type or a part of a name expression (`SortMismatch`). It
binds only through `Spread`.

In an argument of an `expand`, a fresh name is treated like a local
binder of the body (section 6): it is an `Expr`, and is accepted at no
other sort (`SortMismatch`). At a position whose sort is a variable it
determines nothing (section 4). A use written in a type can take a
fresh name too, at a parameter of sort `Expr`: the name is an argument
there, not a type.

A whole list is passed to a macro as an `[Expr]`, by spreading it into
a list written out:

```haskell
expand allEqual [spread xs] [spread ys]
```

A fresh list is not an `[Expr]`, since sorts are compared by equality
(section 3), so it cannot be the argument itself. `[spread xs]` is a
new list, whose elements are read as code.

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
enum :: Macro (Con -> [Con] -> Decls)
macro enum T cons = [d|
    data T = Spread (expand nullary cons)
      deriving (Show, Eq, Enum, Bounded)

    describe :: T -> String
    each describe C
      | C <- cons
      , let label = show C
      = label
  |]

nullary :: Macro ([Con] -> [Constr])
macro nullary cons = each [ PosCon C [] | C <- cons ]

expand enum Color [Red, Green, Blue]
-- is compiled as
data Color = Red | Green | Blue deriving (Show, Eq, Enum, Bounded)

describe :: Color -> String
describe Red = "Red"
describe Green = "Green"
describe Blue = "Blue"
```

The constructors are built by a helper, `nullary`. The argument of
`Spread` is written in type syntax, where a comprehension does not
parse, so the loop cannot stand there.

**Qualifiers.** What follows the `|` is a list of qualifiers, separated
by commas. A qualifier is one of:

- a *generator*, `Pat <- xs`;
- a *name binding*, `let Placeholder = NameExpr`, or a fresh binding,
  `let xs = freshLocals list` ([Fresh names](#fresh-names)).

Nothing else is allowed (`MalformedEach`). There is no boolean
condition, since no code runs, and an ordinary guard cannot stand next
to a loop.

**Generators.**

- `xs` is a term of a list sort `[S]`, read as section 6 says: a head
  variable, a variable of an earlier generator, a fresh list
  ([Fresh names](#fresh-names)), a list written out,
  with or without a `spread` among its elements, a `:` chain, an
  `expand`, or another `each [ … ]`. A list written out or another
  comprehension needs a sort to be read against, which the pattern
  does not give: its elements are read as `Expr`. So
  `y <- [spread vars]`, with `vars` of sort `[Var]`, is accepted, and
  `y` is an `Expr` ([Spreading](#spreading)). An `expand` is
  expanded first, like an argument (section 4). A term of another sort
  is `SortMismatch`. Metadata on the list is ignored.
- `Pat` is a pattern, read against `S` (section 5). It is matched
  against each element in turn.
- **The pattern must match every element.** A pattern that can fail on
  a term of sort `S` is an error where the loop is written
  (`MalformedEach`): a test on an `Expr`, a `Ty` or a `Str`, a `:@`
  pattern, a repeated variable, a list pattern (`[p1, …, pn]`, which
  fails on a list of another length, or `p : ps`, which fails on an
  empty one), or one constructor of a shape that has several. A
  Haskell comprehension would skip the elements that do not match; a
  loop never skips. To leave elements
  out, or to treat them differently, use a recursive macro, where the
  order of the clauses can also express what an element lacks:

  ```haskell
  data Visibility = Hidden

  visible :: Macro ([Field] -> [Field])
  macro visible []                        = []
  macro visible ((_ :@ Hidden :: _) : fs) = expand visible fs
  macro visible (f : fs)                  = f : expand visible fs
  ```

- The variables of `Pat` are the *loop variables*, with the sorts the
  pattern gives them. They are in scope in
  the qualifiers that follow and in the repeated code, and are
  substituted like head variables (section 6). An uppercase word in
  `Pat` at a position of sort `Con` is an uppercase variable, as `C`
  above.
- Several generators nest, as in Haskell: a later one runs once per
  element of an earlier one, and can loop over one of its variables.

**Name bindings in a loop.** A `let` qualifier holds name bindings, in
the forms of this section, string bindings and fresh bindings
included. They can use the
loop variables and the placeholders in scope, those of the `where`
part and of earlier `let` qualifiers, take one value per element, and are in scope in the
qualifiers that follow and in the repeated code. A binding that does
not depend on a loop belongs in the `where` part of the clause. A loop
whose qualifiers are all `let`s runs once.

A loop variable, or a placeholder bound in a loop, cannot have the name
of a head variable, of a placeholder of the `where` part, or of a loop
variable or placeholder of another generator or `let` that is in scope,
in the same loop or in an enclosing one (`MalformedNameBinding`).
Within the pattern of one generator a variable cannot occur twice
either: a repeated variable is a test (section 5), and the pattern of
a generator cannot fail (`MalformedEach`).

**The four forms.**

- *Comprehension.* `each [ e | … ]` is read like a list written out
  (section 6). Against a sort `[S]`, as an argument, as the body of a
  macro, as the list of a generator or as the operand of a `spread`,
  it is a list of terms, and `e` is read against `S`. In code, where
  an expression goes, it is a list expression, and `e` is code. It
  cannot be written in a type, where Haskell has no comprehensions,
  nor in the other places that are parsed as types: the fields and
  constructors of a data declaration, a `deriving` list, a context.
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
  (`MalformedEach`). What follows `Each` must be one pattern: a
  constructor applied to its arguments, or any other pattern in
  parentheses; `Each a b` is rejected (`MalformedEach`). There is no
  alternative form for `\cases`; an `Each` pattern there is rejected
  like any other (`MalformedEach`).
- *Signature.* `each [ f :: ty | … ]`, written as a line of its own at
  the top level of a declaration body, produces one signature
  `f :: ty` per element. The signatures take the place of the line, in
  order. The element must be one name with a type (`MalformedEach`):
  `f` is a binder and `ty` is in a type position (section 6).
  `f` is usually a placeholder bound in the loop. This form is the
  companion of an equation whose name changes with each element:

  ```haskell
  getters :: Macro (RecordDesc -> Decls)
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
  **(verified)**, so signatures cannot be repeated there.

**Empty lists.** A loop over an empty list makes no copies:
`each [ … ]` is `[]`, and an equation, an alternative or a signature
loop leaves nothing behind. If what remains is not valid Haskell, such as a signature
without an equation, GHC reports it.

Loops are run at each expansion, after the clause is selected, as part
of filling the body in (section 6).

#### Spreading

`spread xs` stands for the elements of the list `xs`, in order, in the
sequence where it is written. Each position says which lists it
takes:

| Position | Written | `xs` can be |
|---|---|---|
| Argument of an application | `f x (spread xs)` | `[Expr]`, `[Var]`, `[Con]`, `[Str]`, `[Local]` |
| Element of a list expression | `[x, spread xs, y]` | The same. |
| Component of a tuple expression | `(x, spread xs)` | The same. |
| Argument of a type, positional field of a constructor | `T a (spread tys)`, `Con Int (spread tys)` | `[Ty]`, `[Var]`, `[Con]` |
| Component of a tuple type | `(Int, spread tys)` | The same. |
| Element of a list in a type | `'[Int, spread tys]`, `[Int, spread tys]` | The same. |
| `deriving` list, context | `deriving (Show, spread cs)`, `(Show a, spread cs) => …` | The same. |
| Record field in a declaration | `Rec { ident :: Int, spread :: fields }` | `[Field]` |
| Constructor in a declaration | `data T = A \| Spread cons` | `[Constr]` |
| Argument of a constructor pattern | `C a (Spread xs)` | `[Local]` |
| Element of a list read against `[S]` (section 6) | `[x, spread xs]` | `[S]`. At `[Expr]`, what the first row takes; at `[Ty]`, what the fourth takes. |

The row for a pattern has rules of its own (below). In the other
rows:

- `xs` is a term of a sort that the position takes, in the forms a
  generator accepts: a variable, a fresh list, a list written out, a
  `:` chain, an `expand`, or an `each [ … ]`. Here the position gives the sort that
  a list written out or a comprehension is read against: `[Expr]` or
  `[Ty]` where the elements are code. A `:` chain is read by its
  tail, as in a generator: with `vars` of sort `[Var]`,
  `spread (a : vars)` spreads a `[Var]`, and `a` must be a `Var`. A
  comprehension can be the operand only where the `spread` stands in
  an expression: the first three rows of the table and, where the list
  is written in an expression, the last. The other rows are type
  syntax, where it does not parse; there a computed list comes from an
  `expand`. An `expand` is expanded first. A term of another sort is
  `SortMismatch`. Metadata on the list is ignored. Metadata on an
  element, or inside it, is treated as everywhere else (section 6).
- This is the only way a list reaches code. A variable of a list sort
  is not an expression: the list expression of its elements is
  written `[spread xs]`.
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
  `deriving ()` and an empty context, which are valid Haskell. A
  context needs no parentheses: `spread cs => t` is allowed too.
- A tuple is read as its components written out. If one component is
  left, the result is that component: `(x, spread xs)` with an empty
  list is `x`, as `(x)` is. If none is left, the result is the unit:
  `(spread xs, spread ys)` with two empty lists is `()`. This holds
  for tuple expressions and for tuple types. Elsewhere, a `spread`
  alone in parentheses, `(spread xs)`, is not a tuple: it is allowed
  only as an argument, as in the table.
- In a type, a list written with a tick is a type-level list whatever
  its length: `'[spread tys]` is `'[]` for an empty list, `'[a]` for
  one element and `'[a, b]` for two. A list written without the tick
  is read by GHC as brackets once its elements are written out, so
  `[spread tys]` with one element is the list type `[a]`. The plugin
  never adds a promotion tick.
- In any other position, `spread` is an error (`MalformedSpread`). In
  particular it does not work on the two sides of a function arrow, as
  a component of an unboxed or promoted tuple or of a tuple section,
  as an element of an enumeration or of a comprehension, as an
  argument after `@`, or in a tuple or a tag that is read as a
  structure; a type `a -> b -> c` is built by a recursive type macro.
  The arguments of a type include those of a type or data family
  instance head. `Spread` cannot be the constructor of a `newtype` or
  a constructor in GADT syntax. A field made by a `spread`, and the
  field of `Spread`, have no strictness mark and no `UNPACK` or
  `NOUNPACK` pragma. In a macro clause these are always read as a
  spread, and this section says where each may stand: `spread` or
  `Spread` applied to one argument, in an expression, a type or a
  pattern; a constructor named `Spread` in a declaration; a record
  field whose only label is `spread`, in a declaration, a
  construction, an update or a pattern. `spread` and `Spread` used in
  any other way are a `ReservedName` (above).
- In constructor position and in a pattern the word is capitalised,
  `Spread`, because only an uppercase word parses there.

**Where the elements are code.** A `spread` whose elements are
expressions or types accepts a list of any sort that a hole there
accepts (section 6). This is the rule for every such sort, not an
exception for fresh lists. It is implemented in code and in a list of
terms **(verified: fixtures)**.

```haskell
f (C (Spread xs)) = C (spread xs)                  -- rebuilds the value
f (C (Spread xs)) = g (spread xs)                  -- passes the fields to g
f (C (Spread xs)) = expand m [spread xs]           -- passes them to a macro
```

- Each element stands where the `spread` is, as a hole of its sort
  would. A lowercase name in a type is a type variable.
- This is not a conversion. The list keeps its sort: with `vars` of
  sort `[Var]`, `expand m vars` is still rejected where `m` takes an
  `[Expr]`, and so is `vars` as a body. `[spread vars]` is accepted:
  it is a new list, whose elements are read as code, like
  `each [ v | v <- vars ]`.
- In a list of terms, the rule holds only at `[Expr]` and `[Ty]`. A
  list read against any other sort `[S]` takes exactly `[S]`: its
  elements are not code.
- At a parameter of sort `[a]`, the variable is determined first
  (section 4), and the first term decides. With `es` of sort `[Expr]`,
  `[spread es, spread vars]` is accepted with `a` as `Expr`, and
  `[spread vars, spread es]` is rejected with `a` as `Var`. Single
  elements behave the same way.
- A fresh list determines nothing, and is read against what the other
  terms determine, which must be `Expr`. `[spread xs]` alone at `[a]`
  is `AmbiguousSort`.
- The tail of a `:` chain is not a `spread`: it takes exactly the
  sort of the list. So `a : vars` is rejected at `[Expr]`; write
  `[a, spread vars]` or `a : [spread vars]`.
- A `spread` of a fresh list reads it, so the scope rules apply
  (below). `[spread xs]` as the whole body of a clause is an error: it
  is outside every pattern.
- Nothing that was accepted before changes its meaning.

**In a pattern.** `Spread xs`, as an argument of a constructor
pattern, stands for one variable pattern per name of the fresh list
`xs`, in order. Implemented, with the rules of the list below and the
four scope rules **(verified: fixtures)**.

- An empty list contributes nothing: `C (Spread xs)` is then the
  pattern `C`. In a `let` or `where` binding, GHC then warns that the
  pattern binds no variables (`-Wunused-pattern-binds`)
  **(verified)**.
- The operand is a fresh list, written as a bare word. Any other bare
  word is `SortMismatch`: a variable or a placeholder of another sort,
  or a name that the clause does not bind. Such a name is never read
  as a pattern variable. One of the four words of
  [Repetition](#repetition) is a `ReservedName`, here as everywhere.
- A bare word is an unqualified identifier, of either case. So
  `Spread Xs` is `SortMismatch`: a fresh list is lowercase. An
  operand that is not a bare word is `MalformedSpread`: `_`, a
  qualified name, anything larger. Parentheses around the word are
  ignored, and so are those around the `Spread`: `C ((Spread (xs)))`
  is `C (Spread xs)`.
- `Spread _` does not stand for the remaining fields: without a list,
  the number of fields is not known. `C{}` ignores every field, and a
  fresh list that nothing reads ignores some.
- Each name is bound as a plain variable. There is no strictness
  mark, no type annotation and no sub-pattern per field.
- The constructor is written in prefix form. It can be a fixed
  constructor, an uppercase variable or an uppercase placeholder. It
  can have type arguments: `C @t (Spread xs)`.
- `Spread` itself takes no type argument: `Spread @t xs` is a
  `ReservedName` **(verified: fixtures)**.
- Fixed patterns can stand on either side: `C a (Spread xs) _`. Two
  spreads can stand in one pattern, with two lists:
  `C (Spread xs) (Spread ys)`.
- The pattern can stand in any pattern of the body whose variables
  are local binders (section 6). For example: in a case alternative, `\case` and
  `\cases` included, a lambda, a function equation, a `let`, `where`
  or `do` binding, a generator of a Haskell comprehension, a pattern
  guard, and inside another pattern, as in
  `(C (Spread xs), D (Spread ys))`. It works in the loop forms too:
  `Each C (Spread xs) | … -> e` and `each f (C (Spread xs)) | … = e`.
- An or-pattern (GHC 9.12 and later) cannot bind variables. So
  `(C (Spread xs); D)` compiles only with an empty list. With names,
  GHC reports an error at the use **(verified: fixture)**.
- The pattern of a generator of a loop is not a pattern of the body:
  it is read against a sort (section 5). `Spread` cannot be written
  there (`MalformedSpread`). The left side of a `let` qualifier, or of
  an item of the `where` part, is not one either: only a name binding
  can stand there (`MalformedNameBinding`), also inside the forms of
  the last bullet.
- In any other place of a pattern, `Spread` is an error
  (`MalformedSpread`): as a function argument (`f (Spread xs) = …`,
  `\(Spread xs) -> …`), in a tuple or a list pattern, in a record
  pattern, in an infix constructor pattern, or directly under `!`, `~`, `@`, a
  view pattern or a signature. The head of a clause is not a pattern of the
  body: `Spread` there is a `ReservedName`, as any other use of the
  word (above).
- A pattern binding at the top level of a declaration body, or in a
  class or instance body, cannot hold a `Spread` (`MalformedSpread`).
  The names it binds are definitions of the using module, not local
  binders (section 6), and a fresh name never defines anything there.
- Nor can a pattern inside a form that the hygiene rule does not look
  into (`MalformedSpread`): arrow notation, a Template Haskell splice,
  a pattern synonym declaration. This holds for everything written
  inside the form, the arguments of an `expand` included.

A fresh list is bound like a variable of the pattern where its
`Spread` stands. Four rules, all checked when the macro is defined
(`FreshNameScope`):

- A fresh list is the operand of at most one `Spread` in the clause.
  The count is of what is written: a `Spread` inside a loop is one,
  and its copies have scopes of their own. With a list made outside
  the loop, every copy binds the same names. That is harmless:
  no copy is inside another. Two patterns in separate
  scopes could share a list without harm, but a limit of one
  `Spread` is simpler to explain and to check.
- A fresh list that something reads, a generator or a `spread`, is
  the operand of a `Spread`.
- Everything that reads the list is written inside the scope of that
  pattern, by Haskell's scoping rules, as the hygiene rule reads them
  (section 6). In a `let` or `where` group, a `rec` block or `mdo`, a
  view pattern in the pattern of a binding or a statement is not in the
  scope of a `Spread` written in another one of the group, or to its
  right in its own pattern: Haskell lets it use no such variable.
  Nothing inside arrow notation, a Template Haskell splice or a pattern
  synonym declaration is in scope, since the rule does not look there.
  A loop variable of sort `Local` cannot be written inside arrow
  notation or a splice either. A fresh name that gets there as an
  `Expr`, through `[spread xs]` or through a macro, is not checked,
  like a local binder passed as an `Expr`: GHC reports what is wrong.
- The qualifiers of a loop are outside the scope of the patterns
  that the loop repeats: the patterns of an `each` equation, the
  pattern of an `Each` alternative. The qualifiers run first and decide the
  copies, and the pattern is part of each copy. So a qualifier
  cannot read a fresh list that a pattern of its own loop binds:
  `each f (C (Spread xs)) | x <- xs = e` is an error. A `let` that
  makes the list reads nothing, and is allowed.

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

A fresh name cannot be written in source code, so nothing can capture
it or be captured by it. Its number is unique within the expansion of
one outermost use, as for a local binder (section 6). That is enough,
because a fresh name is always local. GHC does not report it as
unused, since it starts with an underscore (section 11).

**Constructors.** The elements of a `Spread` list have the shape
`Constr`, which `Macrame` provides (section 3). `PosCon C tys`
declares the constructor `C` with positional fields of those types,
and none if the list is empty. `RecCon C fields` declares it with
record syntax.

```haskell
data SumDesc = Sum Con [Constr]

shape :: Macro SumDesc
macro shape = Sum Shape
  [ RecCon Circle [radius :: Double]
  , RecCon Rect   [width :: Double, height :: Double]
  , PosCon Empty  [] ]

sumType :: Macro (SumDesc -> Decls)
macro sumType (Sum T cons) = [d|
    data T = Spread cons
  |]

expand sumType (expand shape)
-- is compiled as
data Shape
  = Circle { radius :: Double }
  | Rect { width :: Double, height :: Double }
  | Empty
```

The types of a `PosCon` are written in an expression here, so a type
that is not a plain name needs the keyword: `PosCon Just [type (Maybe a)]`
(section 6).

A data declaration never loops. It receives its lists through `spread`;
a list of constructors or of fields that has to be computed is built by
an expression macro, as `nullary` builds the constructors of `enum`
above.

#### What does not repeat

`each` and `spread` exist only where Haskell's syntax has room for
them. These have none, and are listed in section 13:

- `do` statements;
- record fields in a construction, an update or a pattern;
- anything in a pattern, but the arguments of a constructor
  ([Spreading](#spreading));
- signatures in a class or instance body and in a `let` or `where`
  block;
- whole declarations, which are repeated by recursion instead
  (section 9).


## 8. Expression macros

An expression macro is a macro whose body is neither a declaration
quotation nor a type quotation (section 3). Its result can have any
sort but `Decls`, and a use of it stands wherever that sort is accepted
(section 4): in bindings, instance methods, `where` and `let` blocks,
inside the arguments of another `expand`, in a type, and in generated
code.

Where a use stands in code, the expansion replaces it as one
parenthesised term (section 6).

**Arguments are copied, not shared.** An argument is copied once per
occurrence of its variable in the body, and is evaluated at run time as
often as it then occurs:

```haskell
addTwice :: Macro (Expr -> Expr)
macro addTwice x = x + x

y = expand addTwice (expensive 1)    -- y = expensive 1 + expensive 1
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
- A line that is a use of a macro with another result sort is an error
  (`SortMismatch`), and so is a use of a declaration macro anywhere
  else (section 4).

### Expanding a declaration macro

The declarations built from the body (section 6) are spliced into the
module **in place of the use**, in order. Nested uses among them are
then expanded, and so are the `expand`s inside the generated
declarations.

```haskell
unitTypes :: Macro ([Con] -> Decls)
macro unitTypes []       = [d| |]
macro unitTypes (N : ns) = [d|
    data N = N deriving (Show, Eq)
    expand unitTypes ns
  |]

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

  As GHC's parser does, a definition whose first equation has no
  arguments is not joined with the next one, and a documentation
  comment between two equations that are joined is dropped. Every
  equation a macro outputs counts as generated, also one written by
  hand in its body.

  Two equations written in the module are never joined by the plugin.
  If they become adjacent only because what stood between them is
  gone, a macro definition or a use that expanded to nothing, they stay
  two definitions, and GHC reports them as it would have without
  macros.

### Output restrictions

An expansion cannot contain a macro definition. `macro` cannot be
written in a body (`ReservedName`, section 2), cannot be supplied by an
argument, which is written in a module where it is reserved, and cannot
be the value of a built name (`MalformedMacroName`, section 7). The set
of macros of a module is therefore fixed before any use is expanded,
and no use's meaning depends on the order of expansion. Imports and
the module header cannot occur in a declaration quotation at all, so
the module structure is fixed as well.

A body can declare a data type, like any declaration. Such a type is
not a shape that the same module's macros can use: the shapes of a
module are those that its source declares or that it imports. Nor can
`descOf` read it: it reads a declaration that the source of the module
shows
([below](#the-description-of-an-existing-type)).

### Descriptions

Several macros often need the same description of a type: one declares
it, others generate its instances. Writing the field list in each use
would duplicate it. Putting everything in one macro would mean that
nobody can add an instance later without editing that macro.

The solution is to give the description a shape and a name. The shape
is a data type (section 3). The description is a macro of its own with
no arguments, whose result sort is that shape:

```haskell
data RecordDesc = Record Con [Field]

user :: Macro RecordDesc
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
record :: Macro (RecordDesc -> Decls)
macro record (Record T fields) = [d| … |]
```

- A description is an ordinary expression macro. Its body is never
  compiled as an expression: a term of a shape cannot reach generated
  code (section 6). It only exists to be matched by other macros.
- The macros that consume a description are independent of each other
  and of the description. They agree on its shape, which is a type
  that all of them import.
- A new consumer can be added at any time, in any module that can see
  the description, without touching existing code:
  `expand deriveToSchema (expand user)`.
- A description that does not fit its shape is an error where it is
  written, and a use that passes a description of another shape is an
  error at the use (`SortMismatch`).
- A shape with several constructors describes several kinds of type:

  ```haskell
  data TypeDesc
    = Record Con [Field]
    | Sum Con [Constr]
  ```

  A consumer has one clause per constructor. A consumer that supports
  only some of them gets a warning (section 5), and a use with another
  one is `NoMatchingMacroClause`. A consumer that is meant for records
  only is better given a shape that has only records.
- The specification fixes three shapes: `Field` and `Constr`, which
  repetition relies on (section 7), and `DataDesc`, which `descOf`
  gives ([below](#the-description-of-an-existing-type)). The shapes
  that libraries agree on are declared in the core package
  (section 16).
- A macro cannot define a description
  ([Output restrictions](#output-restrictions)). A description is
  written by hand, as a `macro` clause, or read from a data
  declaration by `descOf`.

Shorthands for common combinations are ordinary macros. The name of a
macro can be passed as an argument (section 4), and a whole declaration
is repeated by recursion:

```haskell
derive :: Macro (Macro RecordDesc -> [Macro (RecordDesc -> Decls)] -> Decls)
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

The shape and the metadata tag, which the consumers and the
description import:

```haskell
data RecordDesc = Record Con [Field]

data FieldMeta = Optional
```

The consumers and their helpers:

```haskell
record :: Macro (RecordDesc -> Decls)
macro record (Record T fields) = [d|
    data T = T { spread :: expand recordFields fields }
      deriving (Show, Eq)
  |]

recordFields :: Macro ([Field] -> [Field])
macro recordFields fields =
  each [ field :: expand fieldType f | f@(field :: _) <- fields ]

fieldType :: Macro (Field -> Ty)
macro fieldType (_ :@ Optional :: t) = [t| Maybe t |]
macro fieldType (_ :: t)             = [t| t |]

deriveToJSON :: Macro (RecordDesc -> Decls)
macro deriveToJSON (Record T fields) = [d|
    instance ToJSON T where
      toJSON v = object (each [ expand jsonKey T field .= field v | (field :: _) <- fields ])
  |]

deriveFromJSON :: Macro (RecordDesc -> Decls)
macro deriveFromJSON (Record T fields) = [d|
    instance FromJSON T where
      parseJSON = withObject label (\o ->
        expand apply (pure T) (each [ expand parseField T o f | f <- fields ]))
  |]
  where
    label = show T

apply :: Macro (Expr -> [Expr] -> Expr)
macro apply f []       = f
macro apply f (x : xs) = expand apply (f <*> x) xs

parseField :: Macro (Con -> Expr -> Field -> Expr)
macro parseField ty o (field :@ Optional :: _) = o .:? expand jsonKey ty field
macro parseField ty o (field :: _)             = o .: expand jsonKey ty field

jsonKey :: Macro (Con -> Var -> Str)
macro jsonKey ty field = key
  where key = show (uncapitalize (dropPrefix (uncapitalize ty) field))

fieldNames :: Macro (RecordDesc -> Expr)
macro fieldNames (Record _ fields) =
  each [ name | (field :: _) <- fields, let name = show field ]
```

A description and its uses:

```haskell
user :: Macro RecordDesc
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
- The signatures say what each macro works on. `recordFields` takes
  fields and gives fields, to be spread into a declaration;
  `fieldType` gives a type; `jsonKey` gives a string literal, which
  stands in an expression; `fieldNames` gives an expression, the list
  that its comprehension writes out.
- `T` is an uppercase variable (section 7): it is the `User` of the
  description, used as the name of the type, as its constructor, and
  in `show T`. `parseField` and `jsonKey` take the same name in a
  lowercase variable, since they only compute with it.
- Choosing per field needs clauses, and a loop has none. That is why
  the choices live in helper macros.
- `record` cannot build its fields in place, because a comprehension
  cannot be written in a type. `recordFields` builds them as a list of
  fields, and the declaration spreads that list.
- `deriveFromJSON` builds the value positionally, since `do`
  statements do not repeat. It relies on the parsers being in the order
  of the constructor's fields, which holds because both come from the
  same description.
- `o` is a local binder of the body. It is renamed (section 6) and
  passed to `parseField` as an `Expr`.
- `recordFields`, `fieldType`, `parseField`, `jsonKey` and `apply` are
  helpers. A library can keep them unexported: the names after `expand`
  in the consumers' bodies are resolved in the library (section 4).
- The key is computed in one place, `jsonKey`, and is a string
  placeholder: the expansion of `expand jsonKey User userName` is the
  literal `"name"`.

### The description of an existing type

A project that already has its data types should not have to write
each of them a second time, as a description. `descOf` is a built-in
macro that takes the name of a data type and gives its description:

```haskell
data User = User { userName :: Text, userAge :: Int }

expand deriveToJSON (expand asRecord (expand descOf User))
-- descOf gives the term
--   DataDesc User [RecCon User [userName :: Text, userAge :: Int]]
```

`deriveToJSON` is the consumer of the worked example, which takes a
`RecordDesc`; `asRecord` is an ordinary macro that makes one from the
result of `descOf` (below).

`Macrame` exports the macro and the shape of its result:

```haskell
descOf :: Macro (Con -> DataDesc)

data DataDesc = DataDesc Con [Constr]
```

This first version is small on purpose: it works on a type declared in
the module being compiled, in ordinary syntax and without type
parameters. Section 13 lists what is left out.

- `DataDesc` holds the name of the type and its constructors, in the
  order of the declaration. `Constr` is the shape of section 3.
- `DataDesc` has one tag. A record and a sum are not told apart: a
  record is a type with one `RecCon`.
- `descOf` is used like any macro, with `expand`. A module that uses
  it imports it from `Macrame`, and the import is marked as used,
  like that of any macro (section 11).
- A use is checked like any use (section 4): one argument of sort
  `Con`, and a result of sort `DataDesc`. So a sort error is still
  reported before anything is expanded.
- `descOf` has no clauses. It is the one exception to "only a name
  with clauses is a macro" (section 3). To expand a use, the plugin
  reads the declaration instead of selecting a clause (section 4). It
  counts as one expansion (section 12).
- `descOf` can be passed by name, like any macro, for a parameter of
  sort `Macro (Con -> DataDesc)` (section 4). The type name then
  arrives through a variable (below).

```haskell
data Color = Red | Green | Blue
-- DataDesc Color [PosCon Red [], PosCon Green [], PosCon Blue []]

data Shape = Circle Double | Rect { width, height :: Double }
-- DataDesc Shape
--   [ PosCon Circle [Double]
--   , RecCon Rect [width :: Double, height :: Double] ]

newtype Age = Age Int
-- DataDesc Age [PosCon Age [Int]]

data Void
-- DataDesc Void []
```

The result is a term, not text: a type such as `Maybe Int` stands in
it as a `Ty`, and the keyword `type` plays no part.

`DataDesc` has the same fields as the `SumDesc` of section 7. A
consumer that wants a `RecordDesc` gets it with an ordinary macro:

```haskell
asRecord :: Macro (DataDesc -> RecordDesc)
macro asRecord (DataDesc T [RecCon T fields]) = Record T fields
```

- `Record` assumes that the constructor has the name of the type. The
  repeated variable `T` tests that (section 5).
- The clause covers one length of the list and one tag, so the macro
  gets `IncompleteMacroClauses`, and a use on any other type is
  `NoMatchingMacroClause`.

**Which declarations are accepted.** `descOf` accepts a `data` or
`newtype` declaration that:

- is written in the source of the module being compiled;
- is in ordinary syntax, not GADT syntax, with no type parameters;
- has only constructors named by identifiers, positional or record.

Details:

- Fields declared together, as `width, height :: Double`, are two
  fields.
- A constructor declared infix with an identifier, as in
  ``data P = Int `Pair` Int``, is a `PosCon`.
- A type with no constructors gives an empty list.
- A constructor written with empty braces, as `C {}`, is a `PosCon`
  with no fields.
- A kind signature, written on the declaration or standalone, is
  accepted and ignored. GHC rejects one that gives parameters to a
  declaration with constructors; a declaration with no constructors
  and such a kind, as `data W :: Type -> Type`, gives an empty list.
- These are accepted and ignored: strictness marks, `UNPACK` pragmas,
  `deriving` clauses and doc comments. A field `!Int` is described as
  `Int`.
- A use written in the type of a field, as in
  `data T = T (expand pair Int)`, is expanded first, as in an argument
  (section 4). It is expanded again for each `descOf` that reads the
  declaration, as part of that outermost use. An error in it is
  reported once, at the declaration. If it involves a suspended macro
  (section 3), the declaration cannot be described: a `descOf` that
  reads it has its outermost use replaced by a stand-in, with no
  message. A declaration that leads back to its own description this
  way, as `data T = T (expand f (expand descOf T))`, is a `MacroCycle`
  (section 12). Anything else in the type of a field is treated as in
  a type written in an argument (section 10).

Everything else is an error (below):

- a type that the module imports (`NotLocalType`);
- a type that the source of the module does not show, because a macro
  or a Template Haskell splice generates it (`UnknownType`);
- a declaration with a feature that is not supported
  (`UnsupportedDeclaration`): type parameters; GADT syntax,
  existential variables, a context on a constructor or on the type; a
  constructor that is an operator;
- a name that is not a data declaration (`UnsupportedDeclaration`
  too): a type synonym, a class, a type family, a `type data`
  declaration. A data instance cannot be named: its name is that of
  the family.

**The type name.** It is a fourth kind of name that the plugin
resolves itself, after macro names, sorts and tags (section 11).

- Only a name written in the module being compiled is resolved, and a
  built name (section 7), which belongs to the using module. A name
  written in any other module cannot be a type of this one, and is an
  error without being resolved (`NotLocalType`). This differs from
  ordinary names, which fall through to the using module when they
  are not in scope where they were written.
- The name is resolved as a type, at the top level of the module, by
  the plugin's resolver.
- It must be one type (`UnknownType`, `AmbiguousType`), declared in
  the source of the module (`NotLocalType`).
- The answer is compared with GHC's after renaming, like every name
  the plugin resolves (`ResolutionMismatch`).

The use and the declaration can come in any order, as for any use
(section 4):

```haskell
expand jsonFor Account          -- fine
data Account = Account { accountId :: Int }
```

Only a Template Haskell splice divides the module, as it does for GHC
(section 11): a use written before a top-level `$(…)` does not see a
type declared after it. GHC would also reject generated code there
that refers to the type. A built name takes the segment of its
outermost use. So does a name written in a clause of this module that
reaches `descOf` through a variable: the clause's code takes the place
of the use.

The name can reach `descOf` in several ways:

| The name is | Result |
|---|---|
| Written at the use, or in a clause of this module | Resolved in this module. |
| A head variable bound to a name written in this module | Resolved in this module. |
| A built name | Resolved in this module. |
| Written in another module: in a clause of it, or in an argument that one of its clauses passes | `NotLocalType`. |

The second row is the usual wrapper, defined in a library:

```haskell
jsonFor :: Macro (Con -> Decls)
macro jsonFor T = [d|
    expand deriveToJSON (expand asRecord (expand descOf T))
    expand deriveFromJSON (expand asRecord (expand descOf T))
  |]

expand jsonFor User       -- in the module that declares User
```

The name in the result is the argument itself, as it was written: a
qualified name stays qualified, and metadata on it stays. The names
of the constructors come from the declaration, so after
`expand descOf M.User` the type is `M.User` and its constructor
`User`: the repeated `T` of `asRecord` does not match them.

**Where it works.** The outermost use that leads to `descOf` must be
written in the module that declares the type. A description built
with `descOf` can be named and reused in that module:

```haskell
user :: Macro DataDesc
macro user = expand descOf User
```

It cannot be shared with other modules. The body of `user` is
expanded at each use, so in another module `User` is a name written
elsewhere, and the use is an error. A description written by hand has
no such limit.

**What the result means.** The description is the term that the user
would get by writing it by hand as an argument, at the place where
the type name was written.

- The names of the constructors and of the fields, and the types of
  the fields, are those of the declaration. They are identifiers of
  this module, and GHC resolves them with the rest of the module.
- Two names are identical by the rule of section 5: same spelling,
  same module. A field name of the result is identical to the same
  name written by the user in this module.
- The types of the fields are the types as the declaration writes
  them, so a test on a `Ty` compares names as written, as everywhere.
- `descOf` adds no metadata.
- Every name of the result carries the source location of the type
  name, where it was written. An error that GHC reports about one of
  them points there, not at the declaration (section 12).
- There is no new rule for hygiene, capture or the origin of names.
  One consequence: a local variable around the use can capture a name
  of the result, as it can capture a name of a hand-written argument.
  In `f userName = expand g (expand descOf User)`, a reference to the
  field that `g` generates means the parameter. Nothing reports it:
  `MacroNameCaptured` is about names written in clauses.
- A type that only a use of `descOf` names is not kept alive
  (section 11). If nothing in the generated code refers to it, GHC's
  "defined but not used" warning is correct.

The declaration is not changed, and nothing is generated by `descOf`
itself: its result is a term of a shape, which never reaches code.

**When the errors are reported.** Section 12 lists the four errors.
When each is reported depends on where the type name is written:

| The name is | Reported |
|---|---|
| Written as the argument, at a use in the code of the module | At the type name in the use. `UnknownType` is reported after the other uses expand (below); the others before expansion. |
| Written as the argument, in a clause | At the type name in the clause, when the defining module is compiled, even if the macro is never used, like every error that a definition decides (section 3). An imported type is `NotLocalType` there too: it can be local to no module that uses the macro. |
| The same clause, expanded in another module | `NotLocalType`, during expansion, with a chain. |
| Anything else: a variable, a built name, the result of a use | During expansion, with a chain. |

The plugin reports `UnknownType` and `AmbiguousType` itself. GHC never
sees the name, since the use is gone after expansion.

When the type is not in scope and an expansion of the module defines
a type of that name, the message of `UnknownType` says that the type
is generated by a macro, and to use its description instead. That
needs the top-level names that the expansions of the module define.
The plugin knows them once every use is expanded, as for
`GeneratedNameMismatch` (section 11), so the error is reported after
the other uses are expanded. If the use that would
generate the type fails itself, or if a Template Haskell splice
generates the type, the plain message is given. A line inside a
`[d| … |]` quotation does not count (section 4).

**A limit that is not new.** `descOf` does not change what a consumer
can generate. One limit of section 13 matters more with it, because
the form of the description is no longer chosen by its author: there
is no choice per element in a loop. A list of constructors that mixes
`PosCon` and `RecCon` needs a helper macro with one clause per tag.
The fields of a record are read with their selectors, and those of a
positional constructor with a fresh list (section 7).
[The next subsection](#worked-example-reading-positional-fields) shows
both.

One convention differs too. The worked example says
`userAge :@ Optional :: Int`, and its consumers declare `Maybe Int`.
`descOf` gives the declared type, `Maybe Int`, with no tag. A library
macro can turn one convention into the other; the language does
nothing about it.

### Worked example: reading positional fields

Three consumers of the description that `descOf` gives. Each takes the
constructors one by one with a recursive helper, since a list of
`Constr` can mix `PosCon` and `RecCon` and a loop cannot choose. Each
helper outputs one equation per constructor, and the equations are
joined ([above](#expanding-a-declaration-macro)). The fields of a
positional constructor are bound with a fresh list and a `Spread` in a
pattern (section 7). All three examples are in one fixture, and a test
runs the generated functions **(verified)**.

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

The clause for `PosCon` reads like the one for `RecCon`: a pattern,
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

**Types in step: rebuilding a value.** The equations of `bumpEqs` add
one to every `Int` field. `bumpAll` walks the types and the names
together. The macro that takes the description is left out: it looks
like `render`.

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

Notes:

- Reading the fields is direct. The generated code is what a person
  would write.
- Walking two lists in step still needs a recursive helper
  (section 13). That is why `freshLocals` does not have to give pairs.
- The names reach a helper as `[spread xs]` (section 7).


## 10. Type macros

A type macro is a macro whose body is a type quotation. Its result
sort is `Ty`.

```haskell
fieldType :: Macro (Field -> Ty)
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

A use of a type macro stands wherever a `Ty` is accepted (section 4).
In code, that is wherever Haskell expects a type: in
signatures, field types, type synonyms, instance heads, contexts,
annotations `e :: T`, and type arguments, including the types in
generated code. The expansion replaces the use as one parenthesised
type.

A use of a type macro can also be written where an expression goes, if
a `Ty` is expected there: as an argument for a parameter of sort `Ty`,
as an element of a list of types that a comprehension builds, or as
the right side of an annotated term. In the code of an expression,
where an `Expr` is expected, it is an error (`SortMismatch`).

In a type, `expand` is read by GHC's parser as a type variable. It is
reserved there as it is in expressions (section 2).

### Arguments written as types

In `origin :: expand pair Int`, the argument `Int` is written in type
syntax. Whatever a use in a type passes is written that way, and is
read against the sort of its parameter like any argument (section 6).
Structure is the same term in both syntaxes:

| Type syntax | Is the term |
|---|---|
| `T`, `a`, `M.T` | The identifier. |
| `T a b` | At a shape, the tag `T` with two fields. At a `Ty`, the application of `T` to `a` and `b`, which the test `T x y` matches. |
| `(a, b)`, `()` | The tuple; the unit. |
| `[a]`, `[a, b]` | The list with those elements. |
| `a : as`, `a : b : []` | The same list as in expression syntax: a chain whose operators are all `:` **(verified: it parses in a type)**. At a `Ty`, only if its last tail is `[]` or a list in brackets (section 5). |
| `"text"`, `3`, `'c'` | The literal. A string literal is also a `Str`. |
| `(a :: k)` | The annotated term; matched by `(p :: t)`. |
| `a :@ m` | `a` with metadata `m`. |

What an argument written as a type can be depends on the sort:

- **At a `Ty`**, it is any type. For the tests of section 5, a type is
  taken apart by the table above, and everything else is opaque, as
  operator expressions are: a function type
  `a -> b`, a `forall`, a type with a context, a promoted name or list
  written with a tick (`'T`, `'[a]`), any type operator other than `:`
  and `:@`, a chain that mixes `:` with another operator, and a `:`
  chain whose last tail is not `[]` or a list in brackets. No test
  matches an opaque type.
- **At an `Expr`**, it is an identifier or a literal that parses in a
  type, `"text"`, `'c'` or `3`, and nothing else (section 6). Type
  syntax has no form for an arbitrary expression, and no negative or
  fractional literals: `(-1)` and `2.5` are parse errors in a type
  **(verified)**, and in `expand k -1`, without parentheses, GHC reads
  `-` as a type operator, so the use is `expand k` with no argument
  (`WrongNumberOfArguments`) **(verified)**. So metadata whose
  fields are expressions, like `Default (-1)`, can only be written
  where an expression goes: in a description, which is a macro clause,
  and not in a use that stands in a signature.
- **At any other sort**, it is the structure or the name that the sort
  requires, by the table.

The parameters of a type macro can have any sort.
`expand fieldType (userAge :@ Optional :: Int)` is a valid use,
although its argument is not a type: it is a `Field`.

### Expanding a type macro

The expansion is built as for any macro (section 6). The body is a
type, so every hole in it is in a type position, is a binder as the
variable of a `forall`, is in the argument of an `expand` or of a
`spread`, or is the name after `expand`.

- **Type variables are copied as written.** A type variable of the body
  that is neither a head variable nor a placeholder goes into the
  expansion under its own name. In a signature it is then one of the
  signature's variables: with `withEnv :: Macro (Ty -> Ty)` and
  `macro withEnv t = [t| env -> t |]`,
  `f :: expand withEnv Int` is `f :: env -> Int`, polymorphic in `env`.
  There is no renaming (section 6).
- **A type body can spread but not loop.** `spread` works in a type,
  as in `[t| T (spread tys) |]` and `[t| HList '[spread tys] |]`. A comprehension cannot be written in a
  type, so the list comes from an argument or from an expression macro
  ([Repetition](#repetition)).
- **A type is built in a type body.** An expression macro can return a
  `Ty` that it received, as `typeOf` does (section 4), or one written
  with the keyword `type` (section 6). Anything larger reads better as
  a type macro.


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

assertEq :: Macro (Expr -> Expr -> Expr)
macro assertEq a b =
  if a == b then pure () else assertEqFailed (show a) (show b)

assertEqFailed :: String -> String -> IO ()     -- not exported
```

Here `==`, `pure`, `show` and `assertEqFailed` are the ones in scope in
`Data.Assert`. A module that uses `assertEq` needs none of them in
scope, and `assertEqFailed` need not be exported.

**(Verified with the spike, at uses in another package that imports
none of the names: values; operators, with their fixity; types; data
constructors in expressions and in patterns; classes in instance heads
and in constraints; record fields as selectors and in constructions,
updates and patterns; names that the defining module imports qualified
or unqualified, including from a package that the using package does
not depend on directly; and names that the defining module defines and
does not export. Verified with the implementation, between modules of
one package, with and without code generation, and reading the
defining module from its interface file: the same kinds, the names a
body binds locally left out, the names the outermost use defines left
as written, and an uppercase name looked up in both name spaces;
section 14.)**

Rules:

- **A name that is not in scope where it was written is left as
  written**, and GHC resolves it in the using module. Descriptions
  depend on this. In
  `macro user = Record User [userName :: Text]`, `Record` is a tag,
  which the plugin resolves (below); `User` and `userName` name things
  that are still to be generated; and
  only `Text` is in scope where the description is written. The price
  is that a misspelled name in a body is not reported when the macro is
  defined: it falls through to the use, where GHC reports it as not in
  scope.
- **A name that is ambiguous where it was written is an error where it
  lands** (`AmbiguousName`). If a body writes `insert` in a module that
  imports two different `insert`s, nothing is reported when the macro
  is defined. A use at which that `insert` reaches generated code as a
  reference is rejected, with the defining module and the candidates.
  An uppercase name that is both a type and a constructor is not
  ambiguous: the position where it lands selects the name space. A tag
  is another matter: the plugin resolves it where it is written, and an
  ambiguous one is an error there (`AmbiguousTag`, section 5).
- **Resolution plays no part in a test on code.** A test at an `Expr`
  or a `Ty` compares names as written (section 5): the pattern `Just x`
  matches the argument `Just 1` whatever `Just` means where either was
  written. What such a name was
  resolved to matters only where the name lands in generated code.
  Tags are the exception: they are compared as constructors
  ([below](#names-the-plugin-resolves)).
- **A name that lands in a binding position is not resolved.** The
  function, type, constructor, class or field that it names is defined
  in the using module. There is one exception: a method or an
  associated type defined in an instance body refers to the member of
  the instance's class, and is looked up among that class's members,
  as GHC does **(verified)**.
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
  through a variable. In `enum` (section 7) the
  constructors come from `cons` and the equations of `describe` refer
  to them through the loop variable `C`; they mean the constructors being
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
  with the same spelling in the same name space. A line of a
  `[d| … |]` quotation generates definitions of that quotation, which
  count only for the uses inside it (section 4); the message then says
  that the definition is in a quotation. The message names both
  entities. The remedy is to group the uses in one, as `derive` does
  (section 9), or to write the description in the module that
  generates its type. Definitions written by hand do not count: a
  library body whose private `helper` meets a `helper` of the user is
  the ordinary case that resolution exists for. The warning concerns
  uses outside the module where the name was written. Inside that
  module the name is left as written (below), and GHC itself reports
  the two meanings as an ambiguous name. A name written qualified is
  not judged: a qualified reference is never affected by the rule
  above.
- **Built names are resolved in the using module**, which is the
  module of the outermost use (section 4), however many modules the
  macros in between come from. A name computed by a name binding
  (section 7) occurs in no body, and usually names something that a
  macro generates at the use. A variable is not a built name: it is
  the identifier that was written at the use, and keeps its origin.
  That holds for an uppercase variable too (section 7), so using a name
  where Haskell requires an uppercase word does not change what it
  means.
- **Names implied by syntax follow the using module**: the conversion
  behind a string literal under `OverloadedStrings`, behind a numeric
  literal, or behind `do` under `RebindableSyntax`. See
  [Language extensions](#language-extensions).
- **A body can still write `M.helper`** in its own module `M`. It is an
  ordinary qualified name, resolved where it was written, and means the
  same as plain `helper`.
- **Some forms need names in scope at the use.** A record construction
  with a wildcard (`T {..}`) is left as written: its constructor and
  the variables that fill its fields must be in scope where it lands.
  In the scope of a record wildcard pattern (`T {..}`), or of a pattern
  made by a splice or a quasi-quote, names are left as written too:
  any of them may be a field that the pattern binds. A field reached
  through `HasField` (`r.field`), a `coerce`, and a newtype or `via`
  deriving need the field, or the newtype's constructor, in scope at
  the use. A body that uses them works only where the user has those
  names. A field label in a record update that is ambiguous where it
  was written is reported as `AmbiguousName`. A record pun in a
  construction or an update, `T { name }`, is resolved: its variable
  is looked up like any name. Names written inside arrow notation or
  a Template Haskell splice, and the quoter of a quasi-quote, are left
  as written too. They mean what they mean at the use, and
  `MacroNameCaptured` is not reported for them. The names of a macro
  expanded inside such a form are resolved as usual.

**Uses in the defining module.** When a macro is used in the module
that defines it, the plugin leaves the names of the body as written.
It cannot do otherwise: the uses of a module are expanded before GHC
has resolved that module's names. GHC then resolves them in the same
module, which gives the same meaning, unless a local variable around
the use has the same name. The plugin rejects that case
(`MacroNameCaptured`):

```haskell
sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

f sum = expand sumOf [1, 2]     -- in the defining module: an error
```

In any other module the same line is accepted, and `sum` is the one
that `sumOf` meant: a resolved name is not looked up among the local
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
  `lam :: Macro (Var -> Expr -> Expr)` and
  `macro lam v e = \v -> e`, the use
  `expand lam sum (expand sumOf [1, 2])` is rejected too. A variable
  renamed by hygiene never counts: its name is fresh. Nor does a name
  made by `freshLocals` (section 7).
- *The clauses that count* are all the clauses of this module, however
  they are reached: through a macro passed by name, or through a
  description of this module that another module's macro expands.
- *Splices*: a use written inside a Template Haskell splice is checked
  too, quotations in the splice included. A top-level splice is in no
  declaration group, so the plugin checks the uses inside it just before
  GHC runs it (section 14), and the error stops compilation before the
  splice runs.
- *Timing*: a use before a splice that an expansion generates, in the
  same segment, whose name is defined after that splice, is checked only
  when GHC reaches the definition: until then GHC has not seen it. The
  use may be in a declaration group or in a splice. By then GHC has
  typechecked the code of the use and run the splices before the
  definition. If a splice, or the renaming of a group, fails on the way,
  compilation stops there and the capture is not reported. A type error
  does not stop it: both errors are reported.

Each captured name is reported once for each place where it is written,
and only the captured one: another name of this module's clauses with
its spelling in the same use, a built name, and a name of another
module's clause give no error. Nor does a local variable that the use
binds and that keeps its name (section 6): in
`pattern P z <- C z where P z = C ((\x -> x) z + x)`, the last `x` is
the top-level one, and the module of the macro accepts it **(verified:
fixture)**. When one clause is expanded more than once in a use and a
name of it is captured, there is one error, with the expansion chain of
the first time, which may not be the one where the name is captured
**(verified: fixture)**.

An extra error is still possible. GHC does not always say where a local
variable is written. Examples are a variable that a Template Haskell
splice in a body makes, one that a record wildcard (`T {..}`) uses, a
pun (`T {v}`) whose `v` is a head variable or a placeholder, and, in a
top-level splice, a function that `RebindableSyntax` uses for a literal.
If such a variable has the spelling of a name of this module's clause
that lands in the same use, that name is reported, captured or not.
Giving the local variable another name avoids it **(verified:
fixture)**.

**What has to be reachable.** A resolved name refers to the module that
defines the entity. That module is always available to the using
module: it belongs to a package that the macro's package depends on, or
to the using package itself, where it is reached through the chain of
imports that leads to the macro. A name of a module of the same package
that no import leads to would be rejected ("attempting to use module …
which is not loaded") **(verified on 9.10.3 and 9.12; 9.14.1 accepted
it in the one case tried, which should not be relied on)**.

### Names the plugin resolves

Four kinds of name mean something to the plugin itself, and it needs
them before GHC has resolved the module: the name after `expand`, the
names of sorts and shapes in a signature, tags, and the type named
after `descOf`. The plugin resolves
them by Haskell's rules for top-level names, in the module where each
is written.

- **The scope it uses** is the top level of the module: the names the
  module defines, as its source shows, and the names it imports, as
  the export lists of the imported modules show, with the usual
  meaning of import lists, `hiding`, `qualified` and `as`, and the
  implicit import of `Prelude`. Local variables play no part
  (section 4). A top-level Template Haskell splice divides the module
  as it does for GHC: a name sees the definitions of its own segment,
  between two splices, and of the earlier segments, besides every
  import. A name written in a macro clause belongs to the segment of
  the macro's signature. A name written inside a top-level splice
  belongs to the segment before the splice. A use of a declaration
  macro as a top-level line looks like a splice to the parser, but is
  expanded before GHC sees it. So it does not divide the module, and
  a name inside it belongs to the segment where the line stands.
  Otherwise a use could not name a type declared after it, or after
  another use.
- **What a name must be.** The name of a macro, after `expand` or
  passed by name for a `Macro (…)`, must be one value
  (`AmbiguousMacro`), and that value a macro (`UnknownMacro`). A tag
  must be one data constructor (`UnknownTag`, `AmbiguousTag`). A name
  in a signature must be a sort, a shape or a synonym of one
  (`MalformedSignature`, `MalformedShape`); if it is not in scope at
  all, or ambiguous, GHC reports it, since the signature is real, and
  the plugin suspends that macro (section 3); if it has the wrong
  kind, or leads to a cycle of synonyms, the plugin reports it. The
  type named after `descOf` must be one type (`UnknownType`,
  `AmbiguousType`), declared in the source of the module being
  compiled (`NotLocalType`).
- **Two names are the same if they are the same entity**, wherever and
  however each was written: `Record`, `Shapes.Record` and a `Record`
  imported through a re-exporting module are one tag.
- **GHC is the authority.** When GHC has resolved a declaration group
  of the module, the plugin looks up in GHC's environment every name
  it resolved itself in that group, and compares. A difference is an
  error (`ResolutionMismatch`): a definition the plugin could not see,
  from a splice or an expansion, or otherwise a bug of the resolver,
  which the message says and reports with both answers. The plugin's
  resolver is thus a prediction of GHC's: a case it gets wrong is
  reported, and never silently expanded. The names of a segment where
  an expansion generates a splice are compared at the last declaration
  group of that segment, because GHC's groups don't match the plugin's
  segments there. A use written before that splice, in the same
  segment, belongs to an earlier group: if GHC's typechecker rejects
  its stand-in, GHC's error comes first, and when that error stops
  compilation, the name is not reported. **(Verified with a resolver
  of this kind; section 14.)**
- **A definition that a macro generates is not seen.** The plugin
  resolves these names before any use is expanded. If an expansion
  defines a top-level name that makes one of them ambiguous, the
  comparison with GHC reports it. It also reports a signature that
  names a type which only an expansion of the module defines
  (section 3).
- **In a macro body**, these names are resolved in the defining
  module, when it is compiled, and keep that meaning wherever the
  macro is used. A tag or a macro name that an argument supplies was
  resolved in the module where the argument was written.
- **The type named after `descOf` is the exception.** It is resolved
  only when it was written in the module being compiled, or built
  there. Written in any other module, it is an error without being
  resolved (section 9). A name written in a clause of this module that
  reaches `descOf` through a variable belongs to the segment of the
  outermost use, not to that of the macro's signature (section 9).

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

A macro is a top-level value, its stub (section 3). GHC exports and
imports it like any value, and the plugin leaves export and import
lists alone.

- A module without an export list exports all its macros. A module with
  an export list exports the macros it lists:
  `module Lib (swap, helper) where`.
- `import Lib`, `import Lib (swap)`, `import Lib hiding (swap)`,
  `import qualified Lib` and `import Lib as L` mean for a macro what
  they mean for a value.
- A module re-exports an imported macro by listing it in its export
  list, or with `module Lib`. Any module can do so, compiled with the
  plugin or not **(verified)**. A macro is identified by the module
  that defines it and its name there, so it is the same macro through
  whichever module it is imported.
- A module compiled without the plugin sees a macro as a value of type
  `Macro …`. It can re-export it, and cannot expand it.
- A name that refers to two different macros, or to a macro and to
  another value, is ambiguous where the name of a macro is required,
  after `expand` or for a `Macro (…)` parameter
  (`AmbiguousMacro`). Qualify the name, or narrow an import. GHC never
  sees that use, so it is the plugin that reports it.
- Shapes, synonyms of sorts and the types that declare metadata tags
  are ordinary types, exported and imported as such.
- Macros are not available through a `{-# SOURCE #-}` import.

### Warnings

After expansion nothing refers to a macro or to a tag: the uses and the
clauses are gone. GHC would report their imports as unused, and a macro
that is not exported as defined but not used. The plugin prevents these
false warnings by telling GHC which names were used **(verified with
`-Wall`, for the first three rows; the last two rows carry their own
marks)**:

| Case | GHC would report | What the plugin does |
|---|---|---|
| An imported macro that the module expands, passes by name, or expands in a macro body | `-Wunused-imports`, for the item or for the import | Marks the name of the macro as used. |
| An imported constructor that the module uses as a tag | `-Wunused-imports` | Marks the constructor as used. |
| A macro that the module defines, does not export, and uses | `-Wunused-top-binds` | Keeps the name of the macro alive. |
| A constructor that the module defines, does not export, and uses as a tag, of a shape or of metadata, in a head, a body or an argument | `-Wunused-top-binds`, for the constructor and, if nothing else mentions it, for its type | Keeps the constructor alive, which covers its type **(verified)**. |
| An import or a private definition that only macro bodies use | `-Wunused-imports`, `-Wunused-top-binds` | Marks the imported names as used and keeps the module's own names alive **(verified)**. |

Each name is marked on its own, so GHC's warnings stay exact. With
`import A (swap, other)` and only `swap` expanded, GHC reports that the
import of `other` is redundant **(verified)**. A macro that is imported
and never used, and a macro that is defined, not exported and never
used, get GHC's own warning. The plugin has no warning of its own for
either. A macro that a body of its own module expands or passes by name
is kept alive, even if nothing uses that body, so it gets no such
warning. `descOf` adds nothing to the table: its import is marked as
used, like that of any macro, and the type it names is not kept alive
(section 9).

An import that only the signatures of macros use, for the names of
sorts and shapes, is used by GHC's own account: the signatures are
real.

Warnings about generated code are left to GHC. They are true of the
code that was generated, and are reported at the use, as for code a
Template Haskell splice generates: a generated function that is never
used, a missing signature, a binder named by an argument that shadows
another name, an incomplete pattern match. A macro should generate code
that compiles without warnings, signatures included; a loop can repeat
signatures at the top level of a declaration body (section 7).

There is one exception to leaving generated code to GHC. The author of
a macro never sees GHC's warnings about a body, because the body is
removed from the defining module, and the user cannot fix them. So an
unused local binder of a body is reported by the plugin when the macro
is defined (`UnusedMacroLocal`), and never at a use: fresh names start
with an underscore, which GHC does not report **(verified for an
ordinary name with an underscore)**. A local binder that keeps its
name (section 6) is not reported by the plugin; GHC's own warnings
about it, if any, are reported at the use.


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

A use of `descOf` (section 9) counts like any other use: as one
expansion, with its result as a term under the node limit.

The depth limit and the two size limits are defaults. Each can be
changed with an option of
the plugin, for a component or for one module: `max-depth`,
`max-expansions` and `max-nodes`, as in
`-fplugin-opt=Macrame:max-depth=5000`. A value is a positive decimal
number, at most 9223372036854775807; anything else is an error
(`BadPluginOption`).

After one of these errors, or an expansion error in a nested use, the
rest of that use's expansion is abandoned, so the error is reported
once.

### Locations

Generated code carries the source location of the use written in the
module that produced it. Arguments keep their own locations. The
names in the result of `descOf` have the location of the type name
that was given to it (section 9). An error
GHC reports in generated code therefore points at the use, and an error
in an argument points into the argument. Such an error can name a
fresh name, of a renamed local binder or of a fresh list (sections 6
and 7) **(verified: fixture)**.

An error that arises during expansion is reported at a use written in
the code of the module, and carries the expansion chain, innermost
first. Each frame names a macro and the place where its use is
written. The last frame is the use where the error is reported: the
outermost use, or the use inside its arguments that fails. Every
other frame is an
`expand` written in a clause of the macro of the next frame, in its
body or in an argument of another `expand` of that body. A use in
the type of a field, reached through `descOf` (section 9), is a frame
too: it is written in the declaration. No line is quoted for it: the
declaration is in the module. A use
written in an argument is not in the expansion of the use it is an
argument of, which therefore adds no frame for it
([Termination](#termination)). A line quoted from a clause is given
with its position. For an error at a use written in a clause, the
quoted line is that use, and the use is the innermost frame. An error
whose failing use is the outermost use, or a use written in its
arguments, quotes no line. `ArgumentNotAName` quotes the head
variable, at the binder or in the name expression, or, for a name that
a `spread` declares, the operand of the `spread`. Another error in a
name binding quotes the part that fails: `NamePrefixMismatch` the
`dropPrefix`, and `MalformedMacroName` the name binding of the
placeholder. `AmbiguousName` and `MacroNameCaptured` quote the name, at
the place where it was written. These positions are those of the definitions, which the
macro tables store (section 14). Here `App.hs` uses a macro `checked`
of `Lib.hs`, whose body expands `labelled`:

```
App.hs:12:7: error:
    [Macrame] The name 'accountId' does not start with "user"
        dropPrefix "user" field  (Lib.hs:9:17)
      in the expansion of Lib.labelled, used at Lib.hs:14:22
      in the expansion of Lib.checked, used at App.hs:12:7
```

Messages follow GHC's layout. After the header `file:line:col: error:`,
a short message of one line stays on the header line; any other starts
on the next line, indented by four. A chain of more than ten
frames shows its five innermost and its five outermost frames, with a
line `... <n> more expansions ...` between them
(`... 1 more expansion ...` for one). An error about the type named
after `descOf` gives its own lines, a note or the place of the
declaration, before the quoted line and the chain.

A sort error is reported where the term of the wrong sort is written:
in a clause, when its module is compiled, or in the arguments of a
use, at the use. It gives the sort that was required and what was
found, and for an argument the macro and the parameter:

```
B.hs:14:20: error:
    [Macrame] Wrong sort in the first argument of 'allOf'
        expected: [Expr]
        found:    'xs', an expression
```

A sort error never carries an expansion chain, since none is reported
during expansion.

Errors GHC reports later (scope, type) carry no chain. To inspect what
a macro produced, `-fplugin-opt=Macrame:dump-expansions` prints each
module after expansion.

### Errors

Definitions. These are reported when the defining module is compiled:

| Name | Condition |
|---|---|
| `MalformedMacroHead` | A clause without an unqualified lowercase name written without parentheses, or with a pattern form section 5 does not allow. |
| `MalformedMacroBody` | A clause with guards or several right-hand sides. |
| `MacroArityMismatch` | Clauses of one macro with different numbers of patterns, or a signature with another number of parameters. |
| `MixedMacroKinds` | Clauses of one macro with bodies of different kinds. |
| `DiscontiguousMacroClauses` | The clauses of one name do not form one block, whether a macro was split or a name was used for two macros. |
| `MissingMacroSignature` | A macro without a signature in its module. |
| `MalformedSignature` | A type in a signature that is neither a sort nor a `data` or `newtype` declaration: a class, a type family, a `forall`, a context, a function arrow anywhere but at the top of a `Macro (…)` (section 3); a signature that is not a `Macro …`; a type with the wrong kind, as `Macro Expr Expr` or `Expr Expr`; a type synonym in a cycle; a signature whose synonyms the plugin cannot unfold within its limits (section 14); or a type that the plugin could not load, which is a bug of the plugin and is reported as one. A data type that cannot be a shape is `MalformedShape`. |
| `MalformedNameBinding` | A `where` item, or a `let` qualifier of a loop, that is neither `Placeholder = NameExpr` nor a fresh binding; a cyclic binding; a placeholder or a loop variable with the name of a head variable, or of another placeholder or loop variable in scope; a string placeholder that is uppercase; a fresh list with an uppercase name; `freshLocals` anywhere but at the top of a binding, or not applied to one operand; an operand of `freshLocals` that is not a head variable or a loop variable (section 7). |
| `MalformedEach` | An `each` that is not in front of a comprehension or a prefix equation; a comprehension that stands as a line of a declaration body and whose element is not a signature `name :: Type`; an `Each` that is not the outermost word of a case alternative's pattern; an `Each` followed by several patterns whose first is not a constructor; a qualifier of a loop that is neither a generator nor a `let` of name bindings; an equation or alternative loop with no qualifier; a generator whose pattern can fail on an element of its list (section 7); a repeated equation or alternative with several guarded right-hand sides. |
| `MalformedSpread` | A `spread` or `Spread` in a position that section 7 does not list, as a direct argument of an `expand`, or with a strictness mark or an `UNPACK` or `NOUNPACK` pragma on its field. In a pattern: a `Spread` anywhere but as an argument of a prefix constructor pattern; one in a pattern binding at the top level of a declaration body or in a class or instance body; one inside arrow notation, a Template Haskell splice or a pattern synonym declaration; one in the pattern of a generator of a loop; one whose operand is not a bare word, that is, an unqualified identifier: `_`, a qualified name, anything larger. |
| `FreshNameScope` | A fresh list that is the operand of more than one `Spread`; one that a generator or a `spread` reads and that is the operand of no `Spread`; a generator over a fresh list, or a `spread` of one, written outside the scope of the pattern that binds it, or in a qualifier of the loop whose pattern binds it; a generator over a fresh list, or a `spread` of one, written inside arrow notation, a Template Haskell splice or a pattern synonym declaration; a loop variable of sort `Local` written inside arrow notation or a splice (section 7). |

Definitions and uses. These are reported where the term is written: in
a clause or a signature, when the defining module is compiled, or in
the code of a module, at the use:

| Name | Condition |
|---|---|
| `ReservedName` | `macro` or `expand` defined, bound, named in the import list of an import that is not qualified, or given to a macro as its name; `macro` used as an ordinary name; in a macro clause, `each`, `spread`, `Each` or `Spread` used unqualified as an ordinary name, a variable, a placeholder, a tag or the name of a macro. |
| `MalformedMetadata` | An operator chain that mixes `:@` with another operator; a right side of `:@` that is not a tag, alone or applied to its fields. In a clause or in an argument at a use. |
| `MalformedShape` | A `data` or `newtype` declaration named in a signature, or whose constructor is used as a metadata tag, that has record syntax, type parameters, strictness marks, a context, a constructor in GADT syntax or with existential variables, an operator constructor, or a field that is not a sort, or whose type has the wrong kind, is a synonym in a cycle, or cannot be unfolded within the plugin's limits, or that the module sees only through a `{-# SOURCE #-}` import whose boot file does not declare its constructors (sections 3 and 5). A field of sort `Decls` is a `SortMismatch` instead. Reported at the signature or at the tag. |
| `QuotationInMacro` | A Template Haskell quotation in a body, other than `[d\| … \|]` or `[t\| … \|]` as the whole body, or in an argument of an `expand`. A name quotation (`'f`, `''T`) is not one. |
| `MalformedExpand` | `expand`, written where an expression or a type goes, not applied to a name. |
| `UnknownMacro` | A name written where the name of a macro is required, after `expand` or at a position of sort `Macro (…)`, is not the name of a macro: it is not in scope, or it is a value without `macro` clauses other than `descOf`, a value of type `Macro …` included (section 3); or it is a macro that reaches the module only through a `{-# SOURCE #-}` import (section 11), or a macro whose module has no macro table because it was compiled without the plugin, or without code generation in an earlier run of the compiler (section 14), or an imported macro whose signature names a type of the module being compiled that the module's source does not declare, because a Template Haskell splice or an expansion defines it (section 11); or one whose signature the plugin cannot read back from its interface, which is a bug of the plugin and is reported as one. Each case has its own message. |
| `AmbiguousMacro` | A name written where the name of a macro is required, after `expand` or at a position of sort `Macro (…)`, refers to two different values at the top level of its module. |
| `WrongNumberOfArguments` | A use whose number of arguments is not the macro's arity. |
| `SortMismatch` | A term that does not have the sort required of it: an argument, a body, a part of a structure, a hole in code, the list of a generator or of a `spread`, an operand of a name expression; a macro passed by name whose signature is not the one required, or has sort variables; a pattern that the sort of its position does not allow; a tag applied to the wrong number of fields; a use whose result sort its place does not accept; a body whose kind does not fit the result sort; the two positions of a repeated variable with different sorts; `Decls` anywhere but as the result of a signature, or as the value of a sort variable; a local binder of a body at any sort but `Expr`; an operand of `freshLocals` that is not a list; an operand of a pattern `Spread` that is not a fresh list; a fresh list anywhere but as the operand of a pattern `Spread`, the list of a generator or the operand of a `spread` whose elements are expressions; a fresh name anywhere but in an expression, or at any sort but `Expr` (section 7). |
| `AmbiguousSort` | A use of a polymorphic macro in which no argument determines a sort variable. |
| `UnknownTag` | A tag, after `:@` or at a shape, that is not a data constructor in scope where it is written. |
| `AmbiguousTag` | A tag that refers to two different constructors where it is written. |
| `ResolutionMismatch` | A name the plugin resolved means something else to GHC (section 11). Three cases, each with its own message: GHC finds a definition the plugin could not see, from a Template Haskell splice or an expansion of the module, where the plugin found nothing; GHC finds the name ambiguous between what the plugin found and such definitions; or the two answers disagree otherwise, which is a bug of the plugin's resolver and is reported as one. The first two include a name, in a signature or in a declaration it leads to, that the plugin found not in scope or ambiguous (section 3); the first says whether a line of the module generates the definition, and where. Reported at the name, without an expansion chain, even when an expansion is the cause. |
| `SuspendedUseCompiled` | GHC typechecked a module in which a stand-in replaces a use of a suspended macro (section 3), or was about to run a splice that holds one (section 14), and neither GHC nor the plugin reported the name that suspended it. A bug of the plugin, reported as one, at the use. |

Expansion. These, and in some cases the four errors about `descOf`
below, are the errors that are reported with an expansion
chain, at the outermost use or at the use inside its arguments that
fails (above). All arise while the use is expanded, except
`MacroNameCaptured`, which needs the names GHC resolved and is
detected after renaming (section 14):

| Name | Condition |
|---|---|
| `NoMatchingMacroClause` | No clause matches the use. Only for a macro judged incomplete (`IncompleteMacroClauses`), whatever the warning flags. |
| `ArgumentNotAName` | A qualified identifier in a binding position or in a name expression. |
| `NamePrefixMismatch` | `dropPrefix p e` where `e` does not start with `p`. |
| `MalformedMacroName` | A placeholder used as an identifier whose value is not a valid identifier of the placeholder's class, or is a reserved word, `macro` or `expand`. |
| `AmbiguousName` | A name written in a body, ambiguous in the module where it was written, lands as a reference in generated code (section 11). |
| `MacroNameCaptured` | In the module that defines a macro, a name written in one of its clauses and in scope at its top level lands as a reference inside the scope of a local variable of the same name (section 11). |
| `MacroCycle` | A use is reached again while it is being expanded, with identical arguments. |
| `MacroExpansionTooDeep` | Nested expansions exceed the depth limit. |
| `MacroExpansionTooLarge` | One outermost use causes more expansions than the size limit, or handles a term above the node limit. Reported at the use that fails; the message names the macro of the outermost use. |

The type named after `descOf`. These are reported at the use or at
the clause where the name is written as the argument, without a
chain; or during expansion, with a chain, when the name arrives
through a variable, is a built name or the result of a use, or was
written in another module (section 9):

| Name | Condition |
|---|---|
| `UnknownType` | The argument of `descOf` is not a type in scope where it was written. If an expansion of the module defines a type of that name, the message says so (section 9). If the type is declared after a top-level Template Haskell splice that the name stands before, the message says so too. |
| `AmbiguousType` | The argument refers to two different types where it was written. |
| `NotLocalType` | The argument is a type that the module being compiled imports, or a name written in another module. |
| `UnsupportedDeclaration` | The argument names a declaration that `descOf` does not accept (section 9). The message names the feature. |

Warnings:

| Name | Condition |
|---|---|
| `IncompleteMacroClauses` | The clauses of a macro do not cover every argument that its signature allows (section 5). |
| `UnusedMacroParameter` | A head variable, placeholder or loop variable used nowhere in its clause: neither in the body, the qualifiers of its loops included, nor in the `where` part. Not reported if its name starts with `_`, or if it is a head variable that occurs more than once in the head (a test). |
| `UnusedMacroLocal` | A local binder of a body that the body never uses. Reported when the macro is defined. Not reported if its name starts with `_`, nor for a binder that keeps its name (section 6). |
| `GeneratedNameMismatch` | A name lands as a reference, was resolved to an entity in the module where it was written, and another outermost use of the using module generates a top-level definition with the same spelling in the same name space (section 11). |
| `MetadataOperatorInScope` | A module compiled with the plugin defines an operator `:@`, or one of its imports brings one into scope without a qualifier (section 5). Reported at each definition and at each such import, only if the module gets past renaming and type checking, or if `-Werror` makes the warning an error. |

Each warning is governed by a GHC flag where one fits, and by an option
of the plugin otherwise:

| Warning | Governed by |
|---|---|
| `IncompleteMacroClauses` | `-Wincomplete-patterns` |
| `UnusedMacroParameter` | `-Wunused-matches` |
| `UnusedMacroLocal` | The flag GHC would have used for the same binder: `-Wunused-matches` for a pattern variable, `-Wunused-local-binds` for a name defined by a `let` or a `where` block. |
| `GeneratedNameMismatch` | On by default. Off with `-fplugin-opt=Macrame:no-warn-generated-name-mismatch`. |
| `MetadataOperatorInScope` | On by default. Off with `-fplugin-opt=Macrame:no-warn-metadata-operator`. |

- A warning governed by a GHC flag follows that flag exactly: it is
  given when the flag is on, is an error under `-Werror`, and is
  silent under the flag's `-Wno-…` form **(verified for
  `-Wincomplete-patterns`, `-Wunused-matches` and
  `-Wunused-local-binds`; the first spike established the mechanism
  with a test warning attached to `-Wunused-imports`, a flag that
  governs no warning of the plugin; section 15.2)**.
- The two warnings governed by an option have no flag of their own, so
  they are errors under `-Werror`, like any such warning of GHC
  **(verified for `GeneratedNameMismatch`)**.
- Flags and options can be given for one module with an `OPTIONS_GHC`
  pragma, so a single file can opt out.

Plugin options. These are reported for each module compiled with the
plugin, at line 1, column 1 of the module, unless the parser has
recorded errors:

| Name | Condition |
|---|---|
| `BadPluginOption` | An option of the plugin that is unknown; `max-depth`, `max-expansions` or `max-nodes` without a value, or with a value that is not a positive decimal number of at most 9223372036854775807; `dump-expansions` or a `no-warn-…` option given a value. Each bad option is reported; of several valid values for one option, the last counts. |


## 13. Not in this version

- **Pattern macros.** Macros that expand in a pattern position.
- **Repetition of `do` statements.** Effects are sequenced by an
  expression built by recursion, as `apply` does in section 9.
- **Repetition of record fields in a construction, an update or a
  pattern.** A value is built positionally. `Con { spread = … }` parses
  and could carry them later; what its elements would be is undecided.
  A record constructor is matched with `Con{}`, and its fields are
  read with their selectors.
- **`Local` in a signature.** A macro cannot take or give fresh names
  (section 7), so a helper cannot build the pattern, and every
  consumer writes its own. Lifting this means giving up the scope
  check, or finding a rule for it across macros.
- **`Spread` in other patterns.** Function arguments, tuples, lists.
  Each needs its own rule for an empty list, as on the expression
  side. A function of n arguments can already be built by recursion.
- **Fresh names paired with the elements.** `freshLocals` could give
  each name with the element it was made for. That is the general
  problem of two lists in step (below).
- **A computed list after `freshLocals`.** The operand is a variable.
  A list written out, an `expand` or a comprehension would put terms
  and uses in the `where` part, which holds only names.
- **Anything but a plain variable per field** in a pattern `Spread`.
  No strictness mark, no type annotation, no sub-pattern.
- **`Spread` in a top-level pattern binding**, and inside arrow
  notation, a Template Haskell splice or a pattern synonym
  declaration.
- **A single fresh name in a pattern.** A loop variable of sort
  `Local` cannot be written as a pattern variable. The local binders
  of the body already cover that.
- **Repetition of whole declarations by a loop.** They are repeated by
  recursion (section 9).
- **Repetition of signatures in a class or instance body and in a
  `let` or `where` block.** A loop repeats signatures only at the top
  level of a declaration body (section 7); GHC's parser has no room
  for the form elsewhere.
- **Skipping elements and conditions in a loop**, a choice per element
  inside a loop, and loops over two lists in step. Choices are made by
  helper macros with several clauses, as in section 9. A list is filtered by a recursive macro (section 7).
- **Inspecting declarations**, beyond what `descOf` reads
  (section 9). A macro sees its arguments, and through `descOf` a
  data declaration of the module being compiled. It cannot look up
  anything else: an imported type, an instance, a class. The
  description of a type from another module is shared through a
  [description](#descriptions) written by hand.
- **`descOf` on an imported type.** That needs the types of the
  fields converted from GHC's compiled form back to syntax, and a
  rule for tests on a `Ty` that nobody wrote. An intermediate step is
  to store the text of the declaration in the macro table, so that a
  description is shared between modules compiled with the plugin.
- **`descOf` on a type with parameters.** They can come as a second
  tag of `DataDesc`. The consumers that exist by then get
  `IncompleteMacroClauses`, and a use on a parameterised type is
  `NoMatchingMacroClause`, not wrong code. GADT syntax, existential
  variables, contexts and operator constructors are left out too.
- **Metadata from `descOf`.** It adds none, and the user cannot add
  any per field. A later built-in could take it by name:
  `expand descWith User [userAge :@ Optional]`, where the second
  parameter is a plain `[Var]`, matched by spelling against the
  fields of the type. Strictness marks could become metadata that
  `descOf` adds to a field.
- **Receiving an unexpanded use.** Arguments are always expanded before
  a macro sees them (section 4).
- **Errors defined by a macro.** A macro cannot reject a use with a
  message of its own. An argument of the wrong sort is a
  `SortMismatch`, and an argument that no clause accepts is
  `NoMatchingMacroClause`.
- **Guards**, and macros that call user functions at compile time. Both
  need staging.
- **Matching inside operator expressions**, which needs fixities, and
  inside function types and other opaque types (section 10).
- **Arguments converted to patterns.**
- **Patterns on the right of `::`** (section 5). The right side of
  `(p :: t)` is bound whole, and is taken apart by another macro.
- **Renaming of type variables** bound in a body, and of the local
  binders that keep their names: those in scope where a record
  wildcard, arrow notation, a quasi-quote or a Template Haskell splice
  is written, a term variable that the body uses as a type, and the
  variables bound in a pattern synonym declaration (section 6).
- **`RebindableSyntax` with a local binder.** A literal or a `do`
  block that implicitly uses a local `fromInteger` or `>>=` of a body
  is not seen as a use, and the binder is renamed away from it.
- **Operator names** built by name bindings; numbers as name parts.
- **Operators as `Var` or `Con`** (section 3). A macro cannot define
  or declare something under an operator that an argument supplies.
- **Open macros**, extended with clauses from other modules.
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
- **Sorts that say what type an expression has**, such as `Expr Bool`.
  A sort describes syntax only (section 14 says why).
- **Macros without a signature**, and the inference of signatures.
- **Subsorting and conversions between sorts.** A list is put into
  code with `spread`, and a type is written inside an expression with
  the keyword `type` (section 6).
- **Unions of sorts**, other than a shape with several constructors.
- **Shapes with type parameters, record syntax, GADT syntax or
  operator constructors** (section 3).
- **Shapes and macros that a macro generates** (section 9).
- **Aliases of macros.** A binding `alias = swap` is a value of type
  `Macro …`, not a macro (section 3).
- **Passing a polymorphic macro by name** (section 4). A macro given
  for a `Macro (…)` parameter has a signature without sort variables.
- **A computed name after `expand`** (section 4), and a macro with an
  uppercase name, or with the name of a function of its module.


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
   it is called even then **(verified on 9.10.3, 9.12.2, 9.12.4 and
   9.14.1, with an integer literal written with underscores and
   `NumericUnderscores` off)**. An error in the plugin's options is
   not reported either. If the parser fails outright, the plugin is
   not called at all **(verified)**. Otherwise it collects and removes
   the `macro` clauses, reads their signatures, resolves the names of
   section 11, checks every clause and every use against the sorts,
   adds a stub for each macro, loads the macro tables it needs, and
   expands every use. A macro whose signature names something not in
   scope or ambiguous is suspended, with the macros that depend on it,
   and the outermost uses that involve one of them are replaced by
   stand-ins (section 3): nothing for a line of declarations, and for
   an expression or a type a private value or type of the internal
   module that defines the sorts, written as an original name like the
   stub's constructor **(verified on the four compilers: GHC's renamer
   accepts them wherever a use can stand, kind positions without
   `DataKinds`, deriving clauses, contexts and the whole head of an
   instance declaration included)**. A splice around a stand-in never
   runs: the plugin reports the names first (section 3, and
   `spliceRunAction` in step 3). Wrong kinds and cycles of synonyms are
   the plugin's own errors (section 3): left to GHC, they would be
   reported only after the declarations, stand-ins included, were
   typechecked **(verified: a field with a `deriving` clause, two
   instance heads of one class, `deriving via` and the whole head of
   an instance each report the stand-in instead, on the four
   compilers)**. A type of the module being compiled that an imported
   macro's signature names, through a `{-# SOURCE #-}` import, is read
   from the module's syntax when that macro's sort is read
   **(verified)**. It leaves import and export lists alone. Its own
   warnings are added to the parser's. When the plugin reports an
   error, it moves every warning, the parser's included, next to its
   errors: GHC drops the warnings of a parse that ends in errors. Its
   warnings can belong to one of GHC's warning flags **(verified for
   `-Wincomplete-patterns`, `-Wunused-matches` and
   `-Wunused-local-binds`, and for `-Wunused-imports` with a test
   warning, since no warning of the plugin belongs to that flag: the
   warning is printed with the flag, is an error under `-Werror`, and
   disappears with the flag's `-Wno-…` form)**.
3. `renamedResultAction` tells GHC which names were used (section 11).
   It adds each imported macro and each imported tag that the module
   used to the set of used names that GHC consults when it reports
   unused imports, and each macro of the module that the module used to
   the names GHC keeps alive **(verified: each warning disappears for
   that name alone)**. It keeps alive in the same way each constructor
   of the module that the module used as a tag, which covers its type
   **(verified)**. It runs once per declaration group. At the first
   group, whose environment already holds every import, it makes these
   marks, for every macro name and tag the plugin resolved, and reports
   the imports that bring an operator `:@` into scope
   (`MetadataOperatorInScope`). At each group it reports the operators
   `:@` the group defines, and compares the names that the plugin
   resolved at parse time in that group with GHC's environment
   (`ResolutionMismatch`) **(verified)**. The same action resolves the
   ordinary names of the module's own macro clauses, matches the records
   of `MacroNameCaptured` against the group, and settles those still
   waiting for their name (below). GHC runs
   the module's Template Haskell splices between the declaration groups
   and while it renames them, and, for typed splices and annotations,
   while it typechecks the module. Just before each one runs,
   `spliceRunAction` receives its expression, typechecked **(verified on
   the four compilers: top-level splices written with and without
   `$(…)`, splices in an expression, a type and a pattern, typed
   splices, quasi-quotes and annotations, also under `-fno-code`)**. For
   a top-level splice it matches the records of `MacroNameCaptured` that
   land in it (below). If the splice holds a stand-in, it reports the
   names that suspend macros and that stand, by the splice's position,
   in its declaration group or an earlier one, where both the module's
   own splices and those expansions generate cut the groups, or all of
   them if there are none there. For a typed splice or an annotation
   this is fewer names than GHC has seen; the others were compared at
   their own group already. A name for which GHC finds a definition the
   plugin did not see is reported as by the comparison of section 11;
   else a name the plugin found ambiguous gets the plugin's message;
   else a name GHC resolves otherwise is reported as by the comparison;
   a name GHC cannot resolve either is looked up again through GHC's
   renamer at its place, which reports it with GHC's own message. Then
   compilation stops. Should nothing be reported, it reports the
   stand-in itself (`SuspendedUseCompiled`).
4. `typeCheckResultAction` stores the module's macro table as a module
   annotation, which GHC writes to the interface file. No code runs to
   produce it. Before that, it compares with GHC's final environment
   the names the plugin resolved in a segment that got no declaration
   group (section 11), then reports any name it found ambiguous that
   nothing reported (section 3), and then reports any stand-in
   (section 3) still present: every name that caused a suspension has
   been compared by then, shapes reached only through a tag included,
   so a stand-in is never compiled silently. Settled: the annotation's
   value is the serialised table, built by the plugin; GHC evaluates
   nothing, unlike an `ANN` pragma. Every module the plugin compiles
   stores a table, empty when it defines no macro. For a module
   compiled without code generation GHC drops the annotation: the
   plugin then also keeps the table in memory for the rest of the
   process, and marks the values kept alive as exported in the
   typechecker's result (below). So a module with no table was
   compiled without the plugin, or without code generation in an
   earlier run of the compiler.

**Macro tables.** The table of a module holds the clauses of all its
macros, exported or not, since an exported macro can expand an
unexported one. It holds what the names of their clauses were resolved
to (below): ordinary names, tags, and the macros that a body expands.
It records neither what the module exports nor the signatures of its
macros: a macro is a value, so GHC's interface has both. The stored
resolution is what allows a name written
in a body to be resolved "in the module where it is written" when the
body is expanded elsewhere. Expanding a body can therefore require the
table of a module that the using module does not import. A resolved
macro name gives its module by its unit and its module name, and the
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
stored strings; section 15.2)**. The alternative, a hand-written
serialiser for the whole syntax tree, would have to follow GHC's tree
from version to version, and was rejected for that reason.

Storing text has these consequences:

- The table also stores what is needed to parse the text the same way
  again: the language and extensions of the defining module, since a
  body is read with them (section 3), and the file and position of each
  clause, so that the frames of an expansion chain and the lines
  quoted from a clause point at the definition (section 12).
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

A module compiled without code generation (`-fno-code`, which is how
Haddock and `cabal repl --repl-options=-fno-code` work) keeps no
annotation. On that path GHC drops module annotations and the
top-level values the module does not export, in memory and in an
interface written with `-fwrite-interface`; types and constructors
stay **(verified on 9.10.3, 9.12.2, 9.12.4 and 9.14.1)**. GHC decides
this per module: under `-fno-code` it still generates code for the
modules that a module with Template Haskell or QuasiQuotes enabled
imports, directly or not, and those store their table as usual
**(verified: of three modules checked without code generation, the one
imported by a module with Template Haskell keeps its annotation, and
the other two keep their table in memory; GHC's code generation in the
indirect case and for QuasiQuotes checked by hand on 9.10.3)**.

For a module without code generation the plugin keeps the table in
memory, for as long as the compiler process lives, under the module's
identity and the hash of its source file. A using module reads the
annotation first, and the kept table only when there is none. It
accepts a kept table only when the hash is the one recorded in the
interface it sees for that module, so a table left by an earlier
compilation of another source counts as no table **(verified: a module
of the same name compiled without the plugin in the same process has
no table)**. A kept table is used only while it is the one the plugin
holds for the module: when the module is compiled again, its users get
the new one, also when only its flags changed **(verified in one
process: after an edit of a macro body, and after a change of a CPP
flag, which on 9.10 and 9.12 leaves the hash of the interface
unchanged)**. A module compiled with code generation keeps nothing in
memory **(verified)**. From 9.14 an interface may have no hash of its
source: `-fno-write-if-self-recomp` leaves it out. The plugin then
takes the hash from the module graph, which has it for a module
compiled in the same session **(verified on 9.14.1)**. Only in
one-shot mode, where there is no module graph, does such a module
count as having no table.

The stubs of unexported macros, from which a using module reads their
sorts, would be dropped too. For a module without code generation the
plugin marks the values kept alive (see "Resolving ordinary names") as
exported in the typechecker's result. GHC then keeps them with the
module, in memory and among the declarations of an interface written
with `-fwrite-interface`. The module's export list does not change:
such a value can be neither imported nor documented. Every fixture of
the test suite with several modules is also checked without code
generation, against the same expected output, unexported helper macros
and tables reached without an import included **(verified on the four
compilers, with `ghc --make` and with Haddock as cabal runs it; in
GHCi across reloads, and the declarations of such an interface, by
hand on 9.10.3 and 9.14.1)**. Record field selectors and pattern
synonyms among the values kept alive are kept the same way
**(verified on the four compilers)**.

The kept tables do not outlive the process. Macros of a module that
an earlier run of the compiler checked without code generation cannot
be used from other modules: a use reports that the module has no
macro table (section 12). This is the case of an interface written
with `-fno-code -fwrite-interface` and read by a later run
**(verified)**, and of HLS (section 13). Haddock is not affected: it
checks the modules of a component in one process **(verified with
`cabal haddock` on one component)**, and reads the tables of other
packages from their interfaces, built with code generation
**(verified on the four compilers: `cabal haddock --haddock-tests` on
the test suite of `macrame-base`)**.

**Recompilation.** The plugin asks GHC to recompile a module when its
options change and otherwise leaves the decision to GHC, so that
unchanged modules are not recompiled **(verified: a second build
compiles nothing)**. A module that uses macros of module `A` registers
`A`'s interface file and `A`'s source file as dependencies, each if it
exists; without this it is not recompiled when a macro body changes,
because a module's annotations do not take part in the hash GHC
compares for an import **(verified both ways: with the dependency the
user is recompiled and sees the new clause; without it, it is
stale)**. The interface file alone is not enough: a module that GHCi
or `-fbyte-code` interprets is recompiled from its source without
rewriting its interface file, and a module that GHCi interprets may
have no interface file at all; registering a file that does not exist
makes the load fail **(verified)**. With both registered, an edit of
the source recompiles the user in every mode **(verified in a batch
build, and after switching to bytecode)**. Without code generation
the source file is enough: a reload in GHCi after an edit of a macro
body recompiles the user **(verified by hand on 9.10.3 and 9.14.1)**. The scheme is coarse: any
change to `A`'s interface recompiles the modules that use its macros.
A finer scheme, such as a dependency on a hash of the macro table
alone, is left to the implementation. With names resolved in the
defining module, an expansion can read the table of a module that the
using module does not import, and must be redone when that table
changes. The user registers the files of every module whose table it
read, those it does not import included, so a change two imports away
recompiles it directly, whether or not the modules in between are
rewritten **(verified with two users of a chain of three modules, in a
batch build and under bytecode)**.

**Resolving ordinary names.** A name in a body cannot be resolved when
the body is removed, at parse time. The plugin keeps the names that
occur in the module's clauses and, in `renamedResultAction`, when GHC
has resolved the module, looks each one up in the module's scope
**(verified)**. The table stores, per clause, per spelling and name
space as written, what the name resolved to: the module that defines
the entity and its name there, in GHC's name space, or the candidates
of an ambiguous name. A field label is stored with the constructor of
its construction or pattern, so that two records with one label
resolve apart. A name not in scope is not stored. An uppercase name is
stored in both name spaces. At a use in another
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

Established with the implementation:

- The lookup runs in the renamer hook, after GHC has renamed each
  declaration group: a segment is answered at each of its groups, and
  the last answer is kept; a segment with no group of its own keeps
  the answer of the last group before it. It leaves out the names a
  body binds locally, using the scoping that hygiene computes (section
  6), and the names the body itself binds: the top-level definitions of
  a declaration body, pattern variables, type variables. A pattern
  synonym declaration, where hygiene renames nothing, gets a scoping of
  its own for this **(verified: fixture)**. The method and associated
  type binders of an instance body are looked up among the members of
  the instance's class, as GHC does **(verified)**.
- The names that an outermost use defines are known only at the use.
  The table keeps what each name was resolved to. A name in opaque
  code is resolved when its clause is expanded; a name that stands
  alone, whose place in the result is not yet known (a `Con` argument
  lands both as the `data` binder and in an instance head), carries its
  answers until it lands. A use whose result is declarations is
  expanded twice: once to collect the names its declarations define at
  top level, from the generated declarations, then again with those
  names left as written. Expansion is pure and compares names as
  written, so the two runs agree **(verified)**.
- An uppercase name is looked up in both name spaces, and the place
  where it lands picks the answer; in a type, a name with no type
  answer takes the data constructor, as a promoted constructor
  **(verified)**.
- `GeneratedNameMismatch` is judged when every use of the module is
  expanded: the names each use resolved to an entity, in code or
  standing alone, and still present in its result, against the
  top-level names every other use defines, as collected for the two
  runs above; the names a line of a `[d| … |]` quotation defines count
  only for the uses inside that quotation. A binder of an instance is
  not a reference and is not judged. A field label of a construction or pattern is not judged
  either: GHC looks it up among the constructor's fields. A field label
  of an update is judged only against the fields other uses define;
  under `NoFieldSelectors` a field another use defines is not a value,
  so only such labels are judged against it **(verified)**.
- `MacroNameCaptured` is found after renaming. At a use in the
  defining module, expansion records every name of this module's
  clauses that lands as a value reference, with the location its code
  carries: that of the root where its clause was instantiated, the
  outermost use or a use in its arguments. Fields, constructors and
  types are not recorded, since a local variable cannot capture them;
  binders and names the outermost use defines are left out by the
  rules above. In the renamer hook each record is matched against
  GHC's resolution of that code: a name that GHC resolved to a local
  binder, and that the lookup above found at the top level in the
  clause's segment, is reported, with the binder's position. That lookup
  answers a segment at each of its groups, and a splice that an
  expansion generates cuts a segment into groups. So a record that GHC
  resolved to a local binder before the lookup found its name waits,
  with that binder, and is reported at the first later group whose
  lookup finds the name; if none does, it is dropped. A name once found
  stays found, so that answer agrees with the last one. GHC has then
  typechecked the earlier groups and run the splices before that group.
  If a splice, or the renaming of a group, fails on the way, compilation
  stops and the capture is not reported; a type error does not stop it,
  and both errors are reported **(verified on the four compilers, with
  and without code generation: a use in a splice an expansion generates
  and a use in an ordinary group, both before the definition; a type
  error before the definition; a failed splice; a renaming error)**.
  Generated code carries the location of its root and an argument keeps
  its own, so all the names of a root have one location. A location also
  holds the buffer offsets, which GHC keeps through renaming and
  typechecking and never shows. In the code of a root, a name of this
  module's clauses keeps the offsets where it was written; a name of
  another module's clause and a built name have those of the use. An
  expression that is only a name has the offsets of the name. Any other
  code has none, or those of the use. A record is matched by location,
  offsets and spelling. A local variable without offsets is matched by
  location and spelling: GHC took its location from something else than
  the name, and a capture must not be missed. The offsets also tell
  apart two names of this module written at the same file, line and
  column, as with a file included twice **(verified on the four
  compilers, for a local variable used at the quotation level where it
  is bound)**. GHC keeps no renamed copy of a top-level Template Haskell
  splice, whether it is written in the source or generated by an
  expansion. So a record that lands in one is matched in
  `spliceRunAction`, just before GHC runs the splice, in the same way,
  against the local variables of the typechecked expression GHC is about
  to run, and of the quotations in it, which GHC keeps renamed. Up to
  9.12 the typechecker drops the location of a variable's own name; the
  location of the nearest expression around it is used instead, which
  for generated code is the same, though at the end of a `do` it can
  lack the offsets **(verified on the four compilers: a splice written
  with `$(…)` and one written without it, a splice an expansion
  generates, a local inside a `[| |]`, `[|| ||]` or `[d| |]` quotation
  in the splice, a local from an argument as with `lam`, and a local of
  an argument that the clause's name does not reach)**. A splice nested
  in a declaration is renamed with its group, and GHC keeps its renamed
  code there: its records are matched with the group **(verified for
  splices in an expression, a type, a pattern and an instance method,
  and for a typed splice)**.

**Signatures and stubs.** Established with the second spike
(`spike-sorts/`), for an import of the same package and of another
package; the stub itself is verified with the implementation.

- A signature `name :: Macro …` is left in the module. The plugin adds
  a binding `name = Macro`, with the constructor written as an original
  name of the module `Macrame.Internal.Sorts`, which defines the sorts
  and exports the constructor, so the defining module need not import
  it **(verified on 9.10.3, 9.12.2, 9.12.4 and 9.14.1, with the plugin
  given by `-fplugin` and as a static plugin; for a module that
  imports no module of `macrame` directly, with the static plugin)**. `Macrame`
  re-exports the type `Macro` without the constructor (section 3); an
  original name does not go through any export list. The stub carries the location of the signature,
  since that is where GHC reports a macro that is defined but not
  used.
- Haddock runs the plugin and documents each macro with its signature
  and its comment, and each shape with its constructors **(verified)**,
  also in a component whose modules use each other's macros,
  unexported helper macros included **(verified)**.
- `macro name :: Sort`, which would read better, is rejected by the
  parser ("Invalid type signature") **(verified)**.

**Reading sorts.** The plugin needs the signatures of the macros a
module uses and the declarations of the shapes and tags it mentions,
during `parsedResultAction`.

- For an imported module, the export list is in its interface
  (`mi_exports`), and GHC's own lookup (`lookupGlobal`) gives for each
  exported name: a data type with its constructors and the types of
  their fields, a type synonym with its right side, the stub of a
  macro with its type. All names in them are resolved **(verified)**.
  This works for a module compiled without the plugin
  **(verified)**.
- A type of the module being compiled that an imported stub's type
  mentions, through a `{-# SOURCE #-}` import, is read from the
  module's syntax, like the declarations that signatures and tags lead
  to. If the source does not declare it, because a splice or an
  expansion defines it, a use of that macro is an error
  (`UnknownMacro`).
- The declarations must not be read from the interface itself
  (`mi_decls`). That works the first time an interface is loaded and
  makes GHC panic afterwards ("No mi_decls in PIT") **(verified)**, as
  reading `mi_anns` does (above).
- For the module being compiled, a signature exists only as syntax.
  Its sort was read from the syntax, each name resolved by the
  plugin's resolver, and compared after typechecking with the type GHC
  gave the stub: the two agree **(verified)**, for signatures that use
  a local shape, a local and an imported synonym, a qualified name,
  the operator `:::`, a nested `Macro`, a sort variable, a list and a
  tuple.

**The plugin's resolver.** A resolver of about forty lines builds the
top-level scope of a module at parse time from the names its source
defines (functions, macros, types, constructors) and from the export
lists of its imports, with the implicit import of `Prelude`, import
lists, `hiding`, `qualified` and `as`. After renaming, every name it
resolved was compared with GHC's environment. On a test module with
eleven imports of these forms, all 33 names agree **(verified)**:
macro names after `expand`, sort names in signatures, tags in clauses,
and every other qualified or uppercase name of the module. The cases
covered:

- a local name, plain and under the module's own qualifier;
- a name imported twice, directly and through a re-exporting module,
  which is one entity;
- a macro and a shape re-exported by a module compiled without the
  plugin, which resolve to their defining modules;
- a name that only a `hiding` import brings in, and a name visible
  only under a qualifier;
- a tag imported from two modules as two constructors, which both
  sides give as two;
- a name not in scope, which both sides give as absent.

The resolver of the implementation also covers, each with a fixture
compared against GHC: pattern and type items in import lists, record
fields under DuplicateRecordFields (a field's name carries the first
constructor of its type as parent), package-qualified imports, the
top-level names of pattern bindings, classes, foreign declarations,
data family instances, pattern synonyms and type data declarations,
hiding of constructors and of constructor operators, an explicit
import of Prelude cancelling the implicit one, and names written in
macro clauses, which GHC never sees. A plugin option resolve-all,
meant for the plugin's own tests, makes it resolve every qualified or
uppercase name of a module and compare each with GHC.

**Checking sorts.** The checker needs no unification beyond the sort
variables of one use (section 4) and no subsorting. It runs at parse
time, before any expansion, so that a sort error is reported before GHC
sees generated code.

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
including `where` blocks that scope over guards, and `do` blocks. One
engine does this scoping. It runs when a macro is defined, for
`UnusedMacroLocal` and for the sort check of local binders, and at
each expansion, on the clause's body before substitution. Fresh names
differ at each expansion, so two expansions of one body are never
identical arguments: a cyclic use whose repeated argument holds a
local binder is stopped by the depth limit, not by `MacroCycle`, and a
repeated head variable does not match two such expansions
**(verified)**.

**`descOf`.** Implemented **(verified)**. The message of `UnknownType`
that says the type is generated by a macro comes from the top-level
names the lines of the module define, not those inside a `[d| … |]`
quotation, collected when every
use is expanded: a plain `UnknownType` does not stop the other uses
from expanding, and is refined afterwards, at the name or with its
chain **(verified)**.

- *Reading the declaration.* A reader turns a parsed data declaration
  into a term. The types of the fields are read like types written in
  an argument. The plugin already reads local declarations at parse
  time, for shapes, so the declarations are at hand.
- *Resolving.* A name written as the argument is resolved when the
  use or the clause is checked, before expansion, with the resolver
  used for tags and macro names, and compared with GHC like them. The
  resolver is a pure function of the scopes of the module being
  compiled, so it is also called during expansion, for a name that
  arrives through a variable, a built name or the result of a use, and
  the answer is compared with GHC in the same way. A name written in
  another module is reported without being resolved. Each identifier
  of a term records the module where it was written, which is enough
  to tell a name of this module from any other.
- *Reading the declaration, when.* Every local declaration that
  `descOf` accepts is read once, after the uses are checked, if the
  module, or the body of a macro of another module that it expands,
  names `descOf` at all. A use in a field type is an outermost use of
  the module: its checked term is taken as it is, its arguments are
  not read again, and it is expanded before the other uses. A
  `descOf` that reads a declaration whose field use failed is
  abandoned without a message. Errors of a field type outside its uses
  are kept with the description and reported once, when a use reads
  it.
- *Recognising `descOf`.* It is an ordinary exported value with a
  stub, so the lookup of an imported macro reads its signature as for
  any macro. The plugin then recognises the entity and does not look
  for a table: `Macrame` is compiled without the plugin and has none.
- *Segments.* A top-level use does not divide the module: see
  section 11, "Names the plugin resolves". This part is implemented,
  ahead of `descOf` itself **(verified: fixtures compare the names
  around such lines with GHC)**.
- *No new mechanism* for recompilation or for warnings. The import of
  `descOf` is marked as used like that of any macro **(verified)**, and
  the type is local, so there is no new dependency.

**Fresh names and `Spread` in a pattern** (section 7). All of it is
implemented.

- `Spread xs` as an argument of a constructor pattern is a site of its
  own, like the spread sites of expressions and types. Its placeholder
  is a pattern variable **(verified: fixtures)**.
- The writer has one more container: the arguments of a constructor
  pattern **(verified: fixtures)**.
- Expansion carries the counter of fresh names. A fresh binding takes
  numbers from it, after the local binders of the body
  **(verified: fixtures)**.
- The hygiene walk does not take the placeholder of the spread for a
  local binder, as for any placeholder **(verified: fixtures)**. The
  same walk, run on the checked body, counts the `Spread`s of each
  fresh list and checks the scope of each generator over one and of
  each `spread` of one **(verified: fixtures)**. A `Spread` puts its
  list in scope where the walk puts the variables of its pattern. The
  qualifiers of a loop stand where guards do, and the walk reads them
  outside the loop's patterns. For a `let` or `where` group, a `rec`
  block and `mdo`, the walk keeps two sets of lists: all those of the
  group, for the right sides and the body, and those from outside the
  group and from the `Spread`s to the left, for a view pattern of the
  group. In a body with a loop whose list is a use of a macro whose
  signature has an error, the reads are not checked: the loop is not
  checked either, so a `Spread` in it is not seen. The module fails on
  the error of the signature.
- The leaf sort `Local` is implemented. It touches the sort checker
  and the matching of sort variables. The exhaustiveness check needed
  no change: it treats every leaf alike. Neither did the macro
  tables, which hold the text of a clause **(verified for the tables:
  a fixture uses a fresh binding of another module)**.
- Substitution reaches inside arrow notation, splices and pattern
  synonym declarations, but the hygiene walk does not. So a check of
  its own refuses a `Spread` in a pattern there **(verified:
  fixtures)**. A generator over a fresh list or a `spread` of one
  there is refused too, and so is a loop variable of sort `Local`: the
  walk enters the holes it did not reach last, and knows them by that
  **(verified: fixtures)**.
- For the sorts that a `spread` in code takes, the checker changed in
  four places: a spread site in opaque code; a spread in a list, a
  tuple or an application read as a term in code; a spread in a list
  of terms at `[Expr]` or `[Ty]`; and the operand of a `spread` at a
  parameter of sort `[a]`, which was checked by plain equality once
  the variable was determined. All four are implemented for `[Var]`,
  `[Con]`, `[Str]` and a fresh list. They share one function for the
  lists they take, so they give the same answer. At `[a]` a fresh list
  waits until the other terms have determined the variable. Expansion
  and the writer needed no change: they land and write each element by
  its position, also when the list goes on as a term, through a use, a
  generator or a body **(verified: fixtures)**. One fixture changed:
  `listSort` in `spread/sort-mismatch`, a `[Var]` spread into a list
  read against `[Expr]`, is accepted, and moved to
  `spread/list-names`.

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
  Uppercase variables (section 7) now mark the names that come from an
  argument and stand where an uppercase word is required; placeholders
  are still unmarked.

**Considered and rejected: alternatives to sorts.**

The sort system of this document was reached from a more ambitious
starting point, types in the manner of typed Template Haskell. The
alternatives that were examined are recorded here.

- *Sorts that carry types* (`Expr Bool`). The plugin runs before the
  renamer and cannot type Haskell code, so such an index could only be
  verified by elaborating each macro into a witness function for GHC
  to check. That works for macros whose parameters are plain
  expressions, which are close to ordinary functions, and not for
  descriptions, built names, binding forms or declarations: the result
  type of a description's consumer depends on the value of the
  description. It stays possible later, as an index on `Expr` and
  `Ty` for the macros that have a witness.
- *Indices that nothing verifies*, unified between signatures only.
  In the description macros they are inexpressible or existential, and
  comparing them by spelling rejects programs that GHC accepts
  (`String` against `[Char]`).
- *Letting GHC check the clauses*, by elaborating a macro into a real
  function over the sorts. Arguments at a use are ambiguous without
  the signature, and the errors would be GHC's errors about elaborated
  code, when better errors are the purpose. The surface syntax would
  be the same, so this stays possible as a change of implementation.
- *A dynamic sort* (`Term`, at first `Any`) and macros without a
  signature. It brought implicit casts, sort checks during expansion
  and a condition on every guarantee. No example needed it: sort
  variables cover a term that is only passed on, and tests on `Expr`
  cover a macro that looks at code.
- *Subsorting*: a name accepted as an expression by a relation between
  sorts, a list landing as a list expression, and a sort `Ident` above
  `Var` and `Con`. The table of holes (section 6) says the same for
  names in code, and section 7 for the operand of a `spread` there.
  Nothing more is needed, and sorts are compared by equality.
- *An expression that reads as a type*, the rule of an earlier
  revision, and its counterpart for a type that reads as an
  expression. Replaced by the keyword `type`, which makes `Maybe Int`
  unambiguous and lets any type be passed.
- *Free tags.* In an earlier revision a tag was any constructor-like
  word, compared by spelling, and the shape of a description was a
  convention. A misspelled metadata tag was then silently ignored.
- *Pairs as the elements of a `Spread` list* (`Con`, `(Con, [Ty])`,
  `(Con, [Field])`), and before them constructor terms such as
  `Circle (radius :: Double)`. Three sorts for one position, and no
  way to mix positional and record constructors in one list.
- *One sort for identifiers.* The case of a name would be checked
  during expansion. With `Var` and `Con`, and uppercase variables, it
  is checked where the name is written, and the alias rule of an
  earlier revision (`Con = ty` standing for the identifier itself)
  is not needed.
- *A namespace of their own for macros.* It required the plugin to
  rewrite import and export lists that GHC also reads, to prevent
  three false warnings, and to report unused imports itself, and it
  left one case of re-export unsupported. As values, macros are
  handled by GHC.
- *Exhaustiveness as an error.* A consumer could not support only some
  constructors of a shape.


## 15. Open questions

Everything that is undecided or unverified, as of the last revision of
this document. Section 15.1 lists decisions about the language and the
plugin's behaviour; 15.2 lists facts to establish by experiment; 15.3
lists what was set aside on purpose.

### 15.1 To decide

No decision about the language is open. What is left is deliberately
left to the implementation:

- **The wording of sort errors.** Section 12 gives one example. A
  message should say what was required and what was found in the terms
  of the user's code, not only as two sorts.
- **The recompilation scheme.** Depending on the interface file of the
  module that provides a macro is correct but coarse. A finer scheme,
  such as a dependency on a hash of the macro table, is optional
  (section 14).

The limits of repetition (no record fields by name, no two lists in
step, no choice per element) are not open questions; they are listed
in section 13.

### 15.2 To verify

The mechanisms the plugin relies on have been tried in the two spikes
(section 14), with the exceptions listed here. Thirteen items are
listed. Items 1, 3, 5, 6, 7, 8, 9, 10, 12 and 13 are settled; item 4
is settled except its last claim, and item 11 except its first. Of the
items that remain, item 2 needs a large project, and item 11 can be
settled with the spikes:

1. **The expansion rules and the sort rules themselves.** Settled by
   the implementation: the plugin expands macros and checks clauses and
   uses by these rules. Every example of sections 1 and 3–10 that
   should compile is a fixture, or a part of one, and compiles on every
   supported GHC; the expansions the fixtures show are those stated in
   this document, up to fresh names and parentheses **(verified)**.
2. **The cost of parsing stored clauses again** on a large project
   (section 14). That it works is established; how much time it takes
   is not.
3. **Resolving ordinary names with the binding structure of a body**
   (section 14): leaving out the names a body binds locally and the
   names that the outermost use defines, looking an uppercase name up
   in both name spaces, and detecting a capture in the defining
   module. The first spike resolves names by spelling only. Settled by
   the implementation.
4. **The plugin's resolver beyond the cases tried** (section 14).
   Settled by the implementation: pattern and type items in an import
   list, record fields under DuplicateRecordFields, package-qualified
   imports, and the top-level names that a pattern binding, a class or
   a foreign declaration defines each have a fixture compared against
   GHC. Not tried: a data item (ExplicitNamespaces, GHC 9.14) in an
   import list. The comparison with GHC turns a gap in any of these
   into an error, not into a wrong expansion.
5. **Reading a shape from the syntax of the module being compiled.**
   Settled by the implementation: the fields of a local shape are read
   as sorts, and a test checks that the sorts and shapes read from the
   syntax of signatures equal those read from the types GHC gives the
   stubs and the shapes, for every form of sort.
6. **Attaching the plugin's warnings to GHC's flags** (section 12).
   The mechanism is established for `-Wincomplete-patterns`,
   `-Wunused-matches` and `-Wunused-local-binds`, and for
   `-Wunused-imports` with a test warning. A warning without a flag is
   an error under `-Werror` **(verified with `GeneratedNameMismatch`)**.
7. **Uses, substitution and the keyword `type` in the parsed tree**
   (sections 4 and 6). Settled by the implementation: on every
   supported GHC, fixtures expand a use in a type inside a pattern, the
   expression of a view pattern, the expression of a splice, `deriving`
   and `via`, kind signatures, type applications, the type of a
   `SPECIALISE` pragma, the expression of an `ANN` pragma and each kind
   of quotation, and substitute a head variable or a placeholder in the
   names of the pragmas of a declaration body. The keyword `type` is
   settled too: fixtures expand it as an argument and inside a list on
   every supported GHC, and pin GHC 9.10's error without
   `ExplicitNamespaces`.
8. **Keeping a local tag alive** (section 11). A constructor that a
   module defines, does not export and uses only as a tag is referred to
   by nothing after expansion, and neither is its type, if it declares
   metadata tags and stands in no signature. Names kept alive get no
   "defined but not used" warning. That was tried for values and types.
   The first spike also keeps a constructor alive, but one that ordinary
   code uses, which shows nothing about the warning. Settled: a type is
   covered by its constructor, whether or not a signature names it
   **(verified: fixtures under `-Wall -Werror`)**.
9. **A stub whose constructor is not exported.** Settled: the stub
   names the constructor in `Macrame.Internal.Sorts`, which exports
   it (section 14).
10. **Suspending a macro with an unreadable signature** (sections 3
    and 14). Settled by the implementation, on every supported GHC:
    fixtures put a stand-in in an expression, a type and a line of
    declarations, in every position where a use can stand, kind
    positions without `DataKinds` included; GHC reports the name not
    in scope or ambiguous and, besides it, only references to the
    types a replaced line would have defined; a type that a line of
    the module generates, named in a signature or in a shape, is
    reported as `ResolutionMismatch` with the line's position, and a
    type added by a splice, or by another plugin, without it. Wrong
    kinds and cycles turned out not to be GHC's to report: it would
    typecheck the declarations, stand-ins included, before the
    signature, and report the stand-ins instead; they are errors of
    the plugin (section 3).
11. **Claims to confirm.** Each was stated as verified in an earlier
    revision, but the first spike's README has no record of the test;
    for the last, it records a test between two components of one
    package only. Four are settled: three by the implementation's
    tests (section 14: the annotation is built as bytes and no code
    runs; without the dependency on the interface file a using module
    is stale; with no change nothing is recompiled), and one by the
    spike's second package: data constructors in patterns and classes
    in constraints resolve at a use in another package (section 11).
    One remains, marked "to confirm" where it occurs:
    - GHC's serialiser for annotations fails on the types of the parsed
      tree (section 14, how a clause is stored);
12. **`descOf`** (section 9). Reading a data declaration into a term,
    resolving a name written at a use or in a clause, comparing it
    with GHC afterwards, and recognising a macro without a table are
    done **(verified: a fixture compares the type name with GHC
    through a plugin that removes the declaration after the plugin
    ran)**. So are resolving a name during expansion (a variable, a
    built name, the result of a use), reporting a name written in
    another module, and `descOf` passed by name **(verified: fixtures;
    two compare a name that arrives through a variable, or is built,
    with GHC in the same way)**. The message of `UnknownType` that says
    the type is generated by a macro is done too **(verified: fixtures
    for a type a use generates, at a use and in a clause, through a
    built name, and when the generating use fails)**.
13. **Fresh names, `Spread` in a pattern, and the sorts that a
    `spread` in code takes** (section 7). Settled by the
    implementation: fixtures cover these rules, the forms that section 7
    refuses, and the examples of sections 7 and 9 that use them
    **(verified)**.
    `Spread` in a pattern parses to the same pattern on every supported
    GHC, in the places and with the operands that section 7 names, the
    refused ones included, when the extensions that the surrounding
    syntax needs are on **(verified: unit tests)**. So the plugin can
    tell the forms apart.

### 15.3 Set aside

- **Formatters and linters** do not run the plugin. They see valid
  Haskell, and the extension that section 2 requires, when it is given
  as a pragma, tells them that quotations are in use. A linter may flag the bare top-level lines or the `macro`
  clauses.
- **The features of section 13**, which include support for HLS and
  for macros at the GHCi prompt.


## 16. Packages

The project is meant to live in one repository that holds several
packages. This section records the intent, and what the packages of
this version contain.

- **A core package**, `macrame`, holds the plugin, the module `Macrame`
  with the sorts (`Macro`, `Expr`, `Ty`, `Var`, `Con`, `Str`, `Decls`,
  `:::`, `Field`, `Constr`, `DataDesc`) and the built-in macro
  `descOf`, and the module `Macrame.Shapes` with the shapes and tags
  that companions share (below).
- **A base package**, `macrame-base`, holds general macros that need
  nothing outside `base` and `macrame`, in the module `Macrame.Base`:
  `apply` and `fieldNames` of section 9, and `asRecord`, which turns
  the result of `descOf` into a `RecordDesc`. More advanced tools, such
  as walking two records in step, or consumers for positional
  constructors (section 9), may be added there. Its modules are
  compiled with the plugin, so they cannot be in the core package: a
  library cannot be compiled with a plugin that it defines itself. A
  package that uses its macros depends on both packages. It needs
  `macrame` for the plugin, since GHC loads a plugin only from a
  package that the component depends on **(verified)**.
- **Companion packages**, one per library they serve and named after
  it: `macrame-aeson`, `macrame-openapi3`, one for an optics library,
  and so on. Each depends on the
  core package, on the base package if it uses its macros, and on its
  library, and provides the consumers of
  descriptions (section 9) for that library, such as `deriveToJSON`,
  with the metadata tags those consumers understand.
  A user depends only on the companions they need.

For consumers from different packages to work on the same description,
they must take the same shape, and a shape is a data type (section 3).
The core package is therefore the place to declare the shapes that the
companions agree on and the metadata tags that several of them share.
They are in the module `Macrame.Shapes`, which is compiled without the
plugin: the shape `RecordDesc` of section 9, and the type `FieldMeta`,
which declares the tag `Optional`.

```haskell
data RecordDesc = Record Con [Field]

data FieldMeta = Optional
```

Each is documented by Haddock like any type. A tag that only one
library understands is declared by its companion. More shapes and tags
are added when companions need them.

A package that only declares shapes and tags need not use the plugin
(section 3).

The companion packages rely on the rule of section 11. A consumer in
`macrame-aeson` writes `object` and `.=` as its own module sees them,
and they mean the same wherever the macro is used: the user does not
have to import `Data.Aeson`, nor to import it under a particular
spelling.
