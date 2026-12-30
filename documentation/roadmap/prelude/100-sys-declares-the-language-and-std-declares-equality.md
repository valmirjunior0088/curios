# `/sys` declares the language, and `/std` declares equality

`/sys` comes to hold what the compiler itself types and nothing else, each operation declared at the very type core's table gives it, and equality comes to have one home. `Bool` stays, being an intrinsic. `Eq`, `True`, `False` and `Holds` are the library's: definitions and a family an author could have written, which stand in `/sys` for one reason, that its declarations spell their bounds by them. `Option` is the library's too, and stands there for no reason left. **The next step is a delivery**, [`Option` in `/std`](#1-option-in-std).

## What is wrong today

- **The table needs none of them.** An operation states its bound in function types, for any family of propositions over `Bool` its value at the decision from its value at `true` (`known`, `curios-core/src/intrinsic/signature.rs`), and names no declaration to say it. The certifier reads that row.
- **`/sys` says it a second way.** Fourteen operations take a proof and one hands one back: `Nat/div`, `Nat/rem`, `Int/div`, `Int/rem`, `Int/to_nat`, `Byte/of_nat`, `Flt/to_nat`, `Flt/to_int`, `Flt/of_le_bytes`, `Bytes/get`, `Bytes/slice`, `List/get`, `List/set`, `List/slice`, and `Byte/below`. `projection` (`curios-prelude-build/src/sys_module/projected.rs`) states each bound as `Holds` of the decision, and `operation` (`sys_module/constructors.rs`) crosses to the row by `known_of_holds`. For that, `/sys` declares `Eq`, `True`, `False`, `Holds` and `known_of_holds` (`sys_module.rs`).
- **`Option` is declared in `/sys`, which names it nowhere.** No operation of `/sys` takes or answers one, and no row of core's table mentions it. It came when `/sys` declared host operations that answered one, which are `foreign` declarations of `/std` now. `curios-surface/README.md` keeps it there since "erasure reads a latch's poll and a host call's optional answer as one" "without reaching into `/std`", and says of `/sys` that it holds "the guest outcomes those operations return". A latch's poll answers a `Bool` (`LatchTripped`, `curios-core/src/intrinsic/signature.rs`), no operation of `/sys` returns an outcome, and the compiler writes `/std`'s `Str` and `Char` as it would write this.
- **Equality is in two places.** The family is `/sys/Eq` and what is proved of it is `/std/Eq/sym`, `subst` and `cong`. An author who opens `/std/Eq` reads two re-exports.

## Goal

- `/sys` declares each of the fifteen at its row's own type, its body the node with the proof as it was handed.
- `/std` declares each with the claim, and the crossing: `def get(@T: Type, l: List(T), i: Nat, @ok: Holds(i < List/length(l))) -> T => /sys/List/get(l, i, …)`. No program changes.
- `Eq`, `True`, `False`, `Holds` and the step from a claim to a bound are declared in `/std`, and `Option` with them.
- The certifier's code does not move: it looks no declaration of either root up by name, and reads a bound off core's table.

Shown to work on 2026-12-30 by `run`: a declaration that takes `Holds(i < List/length(xs))` and hands a function the plain bound through that step is accepted, a guard discharges it, and without the guard it is refused, "undischarged bound".

## Settled

- `Bool` stays in `/sys`, and `True`, `False` and `Holds` stay definitions over `Eq`, as [the decision on them](../../design/arithmetic/a-bound-is-stated-in-a-decided-proposition-and-discharged-by-reduction.md) has them.
- **`Holds(b)` is not the bound itself.** Nothing would cross then, and `/sys` would name nothing. But a claim could no longer be matched by `refl()`, nor `False` closed by a match with no arm.
- **No equality of core's own, and no form by which `/std` writes a node.** The first is rejected where the table's bounds are decided, and the second is syntax for one file.

## What it meets

Read on 2026-12-30 and not run, each to be shown by the trial or by its stage:

- **The laws of an operation.** A law of a run is filed under the operation where a declaration the compiler supplies is a call of it (`Called::by` and `Call::of`, `curios-elab/src/law.rs`). `/std/List/set` would be a declaration an author wrote, so a law would be filed under one key and asked under another, and a bound over an updated or sliced run would be proved or not by how the call is spelled. Both have to follow a declaration that only stands for an operation.
- **Reports.** A node is written by its path under `/sys` (`intrinsic_form`), where its reader reaches that path (`writes_operation`, `curios-elab/src/reduce.rs`). They reach it through the re-exports today, so the fifteen are written by the `/std` declaration then, named by a slot of the registry each.
- **A statement written by hand.** A declaration of `/sys` cannot disagree with its row today. In `/std`, a bound too weak is refused by both checkers and one too strong is accepted by both. A test holds each of the fifteen to `Signature::decision`.
- **The prover inside `/std`.** `Eq` stands before the library today, so it is always in scope there. Declared in it, it is withheld from the declarations the prover's own vocabulary reads, as it was before it moved to `/sys`.
- **The cost.** A bound is stated over nodes today, and would be over `<` and `List/length`, so each fill resolves a witness and unfolds, and each call unfolds once more. Not measured. A fixture that names one of the five by its path is renamed: some hundred and twenty files, most of them the certifier's and the board's.

## Stages

### 1. `Option` in `/std`

`/std/Option` declares the family and its constructors, `none` before `some`, at the sorts it has today, and the registry's three names follow (`curios-surface/src/registry.rs`). What reads it does so by its slot: `curios-surface/src/wire.rs`, and erasure's `crossing.rs`. The decision of `curios-surface/README.md` on it, its rationale and its rejection of `Result` beside it are restated by what holds: `/sys` holds what `/sys` itself must name. It waits on nothing.

Check: the prelude's build, the wire's tests, erasure's crossing, and a program whose `foreign` answers an optional value.

### 2. Two operations tried

`List/get` and `List/slice` alone, in a scratch tree, the five staying where they are: `get` is the most read, and what a descent through a node's children goes by; `slice` has a law and a sum in its bound. It answers whether the way out holds and what it costs. **It ends the undertaking there** where `/std` does not certify whole for a reason the design cannot mend, or where what the prelude's build pays is more than the user takes for it, which is asked with the figure.

Check, each beside the compiler it was cut from:
- `/std` certifies whole, `Map`'s node and its reads above all.
- With `l: List(Nat)`, `@w: Holds(s + n <= List/length(l))` and `@at: Holds(j < n)`, `List/get(List/slice(l, s, n), j)` is accepted; without `@at` it is refused.
- A refused `List/get(l, i)` prints the same report.
- Instructions of the prelude's build from nothing and of the library's check; and the erased programs of `programs/`, which should be the same.

### 3. `/sys` at its rows' types

The fifteen in `/std`, each with its claim and its gloss; `/sys` declaring each at its row; the two readers of a law; the registry's slots for what a report writes, and the test that holds a declaration to its row. `a_bound_is_the_tables_proposition_over_the_parameters_it_names` is restated.

Check: the suites of the crates it touches, the library's own tests, the board, and the trial's rows again.

### 4. Equality in `/std`

`Eq`, `True`, `False`, `Holds` and the step declared in the library, the registry naming them there, `/sys` naming none, and every fixture renamed. Three tests take their example from what leaves and need another: `allows_a_constructor_of_a_type_re_exported_out_of_a_closed_root` and `allows_a_closed_root_declaration_through_its_std_facade` (`curios-prelude-build`), and `exposure.rs`'s two. Whether the code the first serves serves anyone then is asked with it.

Check: the compiler's whole suite and the board, whose claims do not move.

## Retirement

`curios-prelude-build/README.md` states what `/sys` holds, `curios-surface/README.md` what the registry names, and the decision on decided propositions where they are declared. Then this file goes.
