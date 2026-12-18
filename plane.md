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

## Left to the builder

- How per-language rule tables are assembled from fragment tables.
- How fragment keyword tables and precedence levels are combined.
- Where the parser builds spans, so the separate `spans.rs` parsers can go.
