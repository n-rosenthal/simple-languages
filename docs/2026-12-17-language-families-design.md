# simple-languages: language families with inheritance

Date: 2026-12-17. Baseline: commit `f762395`, all tests passing.
Status: approved 2026-12-17.

## Intent

simple-languages implements the languages of TAPL over a shared backbone. The
languages should form families in which a child reuses its parent's syntax and
rules and adds only what is new, so that each TAPL chapter costs little code.

## Goals

- Each construct's syntax and inference rules are written once.
- `stlc` and `stlc-ext` belong to the lambda family.
- `stlc-ext` runs on the shared backbone: it gets `Language`, inference rules,
  LaTeX, the generic laws and, as an extension of `stlc`, λ, application and `if`.
- CLI names stay the same. Existing languages other than `stlc-ext` behave the
  same: results, rule names, error messages and LaTeX.

## Non-goals

- A Cargo workspace.
- New languages or strategies (`stlc-name`, `stlc-normal` can come later).
- Redesigning the nameless languages. They move under `lambda/nameless/`.

## `stlc-ext` requirements

- It gets typing, small-step and big-step semantics. Compilation to the
  abstract machine comes later, feature by feature.
- It must pass the generic laws. Where today's behaviour breaks them, the
  language is fixed following TAPL: exhaustive `case`, store typing for
  locations, an uncaught `raise` as an allowed final result, and preservation
  up to subtyping.
- Its output and error text may change to the backbone's rendering. Only the
  concrete syntax is preserved.

## Two kinds of variation

- **Extension** adds syntax or typing. It is modelled by composing fragments.
- **Policy** changes order or strategy over the same syntax. It stays a type
  parameter, as `Variant`, `Strategy`, `Flavor` and `OrderPolicy` do today.

| Language | Inherits from | Adds | Policy variants |
|---|---|---|---|
| `untyped-arith` | none | bools, nats | |
| `typed-arith` | `untyped-arith` | types | |
| `arith-extensions` | `typed-arith` | `not`, binary operators | `-rtl`, `-mixed` |
| `arith` (integer) | shares bools and operators | integers | |
| `lambda` | none | variable, λ, application | `-rtl`, `-name`, `-normal` |
| `stlc` | `lambda` | types, annotations, bools | `-rtl` |
| `stlc-ext` | `stlc` | unit, `let`, pairs, records, variants, refs, exceptions, subtyping | |

The `nameless-*` languages are `lambda` in another representation, not a child.

## Approaches

1. **Regroup folders only.** Quick and safe, but nothing is inherited.
2. **One enum per family with flags**, as `arith/natural` does now. Simple and
   already working, but each parent carries every child's cases.
3. **Composable fragments** (recommended). A child composes its parent's
   fragments and adds its own. More generic code and harder type errors.

## Design

### Fragments

A fragment owns one feature: its syntax node, generic over the final term type,
and its evaluation, typing, compilation, parsing and LaTeX rules.

```rust
enum Bools<T> { True, False, If(Box<T>, Box<T>, Box<T>) }
enum BoolTerm  { Bool(Bools<BoolTerm>) }
enum ArithTerm { Bool(Bools<ArithTerm>), Nat(Nats<ArithTerm>) }
fn step_bools<T: HasBools>(n: &Bools<T>) -> Option<T>
```

A throwaway sketch showed this compiles for evaluation and for one overridden
typing method. It did not cover parsing, spans, rule tables or compilation.

The λ node takes an annotation parameter: empty in `lambda`, a type in `stlc`,
so both share variables, application and substitution.

### Override points

Parents must plan for children that change behaviour:

- **Subtyping** changes type compatibility. Typing rules call a trait method
  that defaults to equality.
- **References** need a store. Fragment functions receive the recursion as a
  closure, which captures any context, so pure fragments never see one.
- **Exceptions** propagate through every construct. Propagation is written once
  over a term's children, not once per fragment.
- **`case`** binds one name per branch, but `Binder` allows one per node. Each
  branch becomes its own node.

### Layout

```
src/
  lib.rs  registry.rs  bin/tapl.rs
  backbone/   syntax/  semantics/  machine/  render/  runtime/
  features/   bools nats operators lambda unit let pairs records variants
              refs exceptions subtyping
  langs/      arith/    natural/ integer/
              lambda/   untyped/ nameless/ stlc/ stlc_ext/
```

`features/` holds behaviour; `langs/` composes fragments and declares names,
examples and policies.

### Literate source

`org/arith.org` generates `src/arith/` and is in sync with it at the baseline.
It stays the source for the arith code, including the `bools`, `nats` and
`operators` fragments. `make check` must keep passing, extended to cover every
tangled path.

## Order of work

Tests pass after every step.

1. Delete stray tracked files (`language.rs:167:19` and similar), `main.rs`, and
   the files in `lambda/` that no module declares (`types.rs`, `typing.rs`,
   `scanner.rs`).
2. Record the current output of every registered language on its examples
   (results, rules, LaTeX), to compare against later.
3. Move files into `backbone/` and `langs/`; update `:tangle` paths.
4. **Trial:** `bools` and `nats` for the arith family, with parser, spans, rules,
   LaTeX and compilation. Stop and review it together before going further. It
   passes if the children reuse the parent's code without copying it. If it
   does not, the plan stops there and the approach is decided again.
5. `lambda` and `stlc` as fragments.
6. `stlc-ext`, one feature at a time, keeping its current concrete syntax. Each
   `Ext*` part and its tests are replaced as the new feature lands.

## Result of the trial (2026-12-24)

The trial passed: the children reuse the parent's code without copying it.
Merged into `main`: `bools`, `nats`, `operators` and `lambda` fragments;
`arith/natural` and `lambda/untyped` composed from them. On the branch
`stlc-on-fragments` (patch `families-stlc.patch`): `stlc` composed from `Bools` and
the annotated `Lambda`. After every step, `tests/golden.rs` (length and hash of
every registered language's output) did not change, apart from the intended
change of the stlc family id to `lambda`.

What the design left open, now settled:

- **Rule tables:** `compose_rules!` concatenates fragment rule enums and
  generates `From<part>`. A language that needs different LaTeX (`stlc`, with Γ)
  keeps its own enum and converts with `From<FragmentRule>`.
- **Parser and spans:** one parser generic over the node type builds both `Term`
  and `SpanTree`, so the separate `spans.rs` parsers are gone for arith and
  untyped lambda. `stlc` still has its own parser and lexer.
- **Annotation parameter:** `Lambda<T, A = ()>`, as sketched. `Annotation` gives
  the printing of `:T`; `same_node` compares annotations.
- **Binders:** the fragment delegates to the `Syntax` service and exposes
  `children_*`, `binder_*`, `rebuild_*` and `same_node_*`.
- **Errors with paths:** every `eval_*`, `type_*` and `try_compile_*` returns
  `Located<E>` with a generic `E: From<fragment error>`; a language that does
  not locate errors wraps and unwraps.
- **Context:** the `type_*` functions take Γ; the recursion closure of a binder
  (`type_lambda`) receives the extended context.
- **Policy:** `OrderPolicy` and `Strategy` stay type parameters.

## Progress after the trial (2026-12-28)

One step each, with `cargo test` and the golden after every one. Everything up to
`system-f` is merged into `main`; from `f-sub` on it was delivered as files for review
and is not merged yet:

- **Fragments:** `Lets`, `Pairs`, `Records`, `Variants`, `Refs` (store), `Exceptions`,
  `Recursive` (iso-recursive `fold`/`unfold`), `Fix` (and `letrec` as parser sugar),
  `Polymorphism` (`ΛX. t`, `t [T]`). The shared standard type is `features/ty.rs`
  (`Ty`, with the `Subtyping` policy, `μ` and type variables).
- **`stlc-ext`** is composed from fragments and is a `Language`. Its state is the
  configuration `t | μ` (a `Program`, which also carries the store typing `Σ`), so
  it uses the generic runner, session, JSON report, laws and golden. Two things the
  generic laws needed: preservation with subtyping asks `after <: before`
  (`Typing::preserves`), and an uncaught `raise` is a small-step result with no
  big-step derivation, so it is outside two laws.
- **`system-f`** (TAPL ch. 23) is a new language in the `lambda` family with its own
  `Type`. The backbone did not change: a small trait, `TypeSyntax`, next to
  `Syntax`, gives substitution of types in terms (`[X ↦ T] t`, with shadowing and
  capture handling). Its rule enums are composed from the fragments with
  `compose_rules!`.
- **`f-sub`** (TAPL ch. 26) shares terms, lexer, parser and operational semantics with
  `system-f`; only the *typing discipline* differs (`BoundPolicy`: `Invariant` for
  System F, `Kernel` for F<:). `Poly::TyAbs` carries an optional bound and the typing
  keeps an environment of bounded type variables; `if` and application are typed in
  `PolyTyping` itself so they use subtyping under that environment.
- **Existential types** (TAPL ch. 24, `features/exist.rs`): `pack` and `unpack` over the
  same `Type` as `system-f`/`f-sub`, with `∃X<:B. T`. `unpack` binds a type variable, so
  `TypeSyntax` gained `type_binder`/`rename_type_binder` and `substitute_type` handles
  shadowing and capture for any such node. `T-Unpack` rejects results that mention the
  abstract type (`TypeEscape`). The encoding with `∀` (24.3) is checked by a test.
- **`f-omega`** (TAPL ch. 29) is a third discipline (`Omega`) over the same `Type`:
  `λX::K. T`, `T T` and kinded `∀`/`∃`. The kind takes the bound's slot (`Type::Kind`,
  `*` being `Top`), so `Poly`, `Exist` and `BoundPolicy` are reused: "the argument fits the
  binder" is now kinding. Types are compared by β-normal form. Terms, lexer, parser and
  semantics are `system-f`'s.
- **`f-sub-omega`** (TAPL ch. 31) is a fourth discipline (`OmegaSub`) over the same
  `Type`: a variable's bound is a type of any kind (`∀F<:G`, `G :: *->*`), `∀F::K` means
  `F <: Top_K`, and `Top` is `Top_*`. Subtyping adds S-Top per kind and S-App (promotion of
  the head of an application); the kernel rule for quantifiers is kept. `Discipline` gained
  `check_bound`. Still no terms, lexer, parser or semantics of its own.
- **Compilation of the System F family** (`system_f/compile.rs`): types are erased;
  `ΛX. t` is a closure of the unit, `t [T]` is `t; unit; apply`, a package is its content,
  `unpack` is `(λx. t2) t1`, and lists use a Scott encoding (`compile_poly`, `compile_exist`,
  `compile_lists`). `Compile::WELL_TYPED_ONLY` limits the correctness law to well-typed
  terms (type erasure does not preserve stuckness of ill-typed ones).
- **Lists** (TAPL 11.11, `features/lists.rs`): `nil[T]`, `cons[T]`, `isnil[T]`, `head[T]`,
  `tail[T]` and `List T`, covariant, in `stlc-ext` (`head`/`tail` of `nil` are stuck in
  small step and an error in big step).
  The same fragment is also in `system-f`, `f-sub`, `f-omega` and `f-sub-omega`
  (`Type::List`; `type_lists_with` takes the subtyping as a function, so it runs under
  Δ; invariant in System F, covariant in F<: and F<:ω, kind `*` in Fω).
- **Amber rule** for subtyping between `μ` types (`Ty::subtype_in`): compare the bodies
  assuming `X <: Y`, flipping the assumptions in contravariant positions, never
  unfolding (the types stay iso-recursive).
- **One grammar for the typed λ terms** (`lambda/typed_syntax.rs`): the tokens and the
  `term`/`atom` productions are written once over a `Grammar` trait that says what to
  build. `stlc` and `system-f` (hence `f-sub`) each give a `Term` builder and a
  `SpanTree` builder, plus their own type parser and hooks (`ΛX. t` as an extra atom,
  `t [T]` as a postfix). `stlc-rtl` already shared `stlc`'s parser. Error messages,
  spans and the golden are unchanged.
- **`stlc` keeps its own rule enums** on purpose: its LaTeX shows annotations
  (`λx:T`), which the fragments, shared with the untyped calculus, do not.

Still open:

- `nameless` is not on fragments (judged low value).
- `org/arith.org` does not yet tangle the fragments (needs Emacs); the browser
  notation switcher, the page for `stlc-ext`, `system-f`, `f-sub`, `f-omega` and `f-sub-omega`, and the WASM build
  were not tested in a browser.

## Left to the builder

- How per-language rule tables are assembled from fragment tables.
- How fragment keyword tables and precedence levels are combined.
- Where the parser builds spans, so the separate `spans.rs` parsers can go.
