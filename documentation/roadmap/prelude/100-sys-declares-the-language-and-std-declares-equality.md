# `/sys` declares the language, and `/std` declares equality

Equality comes to have one home, and `/sys` to hold what the compiler makes from tables of its own and nothing else. `Bool` stays there, being an intrinsic. `Eq`, `True`, `False` and `Holds` are the library's: definitions and a family an author could have written, which stand in `/sys` though nothing there names them. **The next step is a delivery**, [equality in `/std`](#4-equality-in-std).

## What is wrong today

- **Nothing in `/sys` names them.** Each of its operations states its bound in function types, as core's table does, and the claim a program meets is stated by the declaration of `/std` that stands for the operation (`BoundedSyntax`, `curios-surface/src/syntax.rs`).
- **Equality is in two places.** The family is `/sys/Eq` and what is proved of it is `/std/Eq/sym`, `subst` and `cong`. An author who opens `/std/Eq` reads two re-exports.

## Goal

- `Eq`, `True`, `False` and `Holds` are declared in `/std`. No program is written differently.
- The certifier's code does not move: it looks no declaration of either root up by name, and reads a bound off core's table.

## Settled

- `Bool` stays in `/sys`, and `True`, `False` and `Holds` stay definitions over `Eq`, as [the decision on them](../../design/arithmetic/a-bound-is-stated-in-a-decided-proposition-and-discharged-by-reduction.md) has them.
- **`Holds(b)` is not the bound itself.** Nothing would cross then. But a claim could no longer be matched by `refl()`, nor `False` closed by a match with no arm.
- **No equality of core's own, and no form by which `/std` writes a node.** The first is rejected where the table's bounds are decided, and the second is syntax for one file.

## What it meets

Read on 2026-12-30 and not run, each to be shown by the trial or by its stage:

- **The prover inside `/std`.** `Eq` stands before the library today, so it is always in scope there. Declared in it, it is withheld from the declarations the prover's own vocabulary reads, as it was before it moved to `/sys`. `Holds` and `True/qed` are written into a proof and never asked for so, and an attempt that reads one unfinished is made again.
- **The fixtures.** One that names one of the four by its path is renamed: some hundred and ten files, most of them the certifier's and the board's.

## Stages

### 4. Equality in `/std`

`Eq`, `True`, `False` and `Holds` declared in the library, the registry naming them there, `/sys` naming none, and every fixture renamed. Four tests take their example from what leaves and need another: `allows_a_constructor_of_a_type_re_exported_out_of_a_closed_root` and `allows_a_closed_root_declaration_through_its_std_facade` (`curios-prelude-build`), and `exposure.rs`'s two. Whether the code the first serves serves anyone then is asked with it. `SYS_READERS` loses the row `Eq`, and the stand-in `/std` of `curios-verdict`'s `by_name.rs` declares its own `True`.

Check: the compiler's whole suite and the board, whose claims do not move.

## Retirement

`curios-prelude-build/README.md` states what `/sys` holds, `curios-surface/README.md` what the registry names, and the decision on decided propositions where they are declared. `False` is named by its path in [the soundness board's decision](../../design/soundness/the-soundness-board.md), `xboard/README.md`, `.claude/commands/hunt-false.md` and two of `.claude/rules/`, `checking.md` and `findings.md`; `SYS_DESCRIPTION` says that `/sys` holds the propositions its operations state. Then this file goes.
