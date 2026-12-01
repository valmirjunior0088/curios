# An equation with a record literal is solved by its fields

**Not refined yet.** This is an incompleteness, and a quiet one: taking apart a proof that a record literal equals a term that is no variable is accepted, and assumes nothing. A true equation is then refused further on, and no report says that the step before it taught nothing.

**Its next step is a bounded investigation, stage 1.** It ends in the rule stated in its theory decision, with the attacks it held against, or in the attack that refuses it.

## What is wrong today

- **A literal against a call solves nothing.** Over `g: (Nat) -> {Nat, Nat}`, `c`, `m` and `n` of `Nat` and `h: Eq()((m, n), g(c))`, `let refl() = h` is accepted, and `Eq/refl()` at `Eq()(m, g(c).0)` after it is refused as a mismatch, `` inferred: `Eq(@Nat)(m, m)` ``. With a variable `p: {Nat, Nat}` in place of `g(c)`, the same step and the same proof are accepted. Both are checked on standard input over the code of `de57b319a`.
- **Inversion solves a variable, or a field of one** (`curios-analysis/src/invert.rs`, [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)). `g(c)` is neither, so the equation is left undecided, and the literal is not taken apart against its fields.

## Known

- **Two values of a record are one where their fields are**, by the eta that conversion has. So a literal equals `g(c)` exactly where `m` is `g(c).0` and `n` is `g(c).1`, each an equation that inversion solves already.
- **What a program writes instead.** `Eq/cong((p) => p.0, h)` states the first field's equation, and `Eq/cong((p) => p.1, h)` the second's. A helper that takes the record as a variable, called at `g(c)`, proves both. No program in the tree is written around it.
- **Both checkers read the one unifier**, so a wrong solution is admitted by both. The questions about an arm's field equations that [the soundness findings](../soundness/000-findings.md) hold as uncertain, and what a variable with no type fits ([A checker refuses what it cannot find](../soundness/100-a-checker-refuses-what-it-cannot-find.md)), are about solutions of the kind this adds to. This waits on none of them, and its attacks cover each where this adds to it.

## The draft

Where one side of an index equation is a literal of a record type and the other is a term whose type is that record's and which is no literal, the equation is taken as one for each field, the literal's against that field read off the other side. Each is then solved, held undecided or found to clash by the rules that stand, so a field's variable is solved to the other side's field where it fits and does not reach itself.

## Open

- Which records are taken apart: a tuple, a struct whose representation the judgment may read, and whether one still inside its own declaration is, where conversion has no eta for it.
- What a hidden field and a field that is a proof each give, since conversion compares the first and not the second.
- What a field whose type reads an earlier field is compared at, and what a field at a sort fits.
- What bounds it, where the other side's own fields are records in turn.
- Whether an equation that is still left undecided is reported, so that a step that teaches nothing is told from one that does.

## Stages

1. **The rule and its attacks.** The draft is made the decision's, with *Open* answered. Each of these is attacked with a module in Curios/Core: a variable solved to a field that reaches it through what is in force, a value put at a lower sort through a field, two proofs taken for one, a hidden field left out, and a clash found where there is none. One admitted at `False` is a ticket before anything else. Check: the decision states the rule, and each attack that held is written up for stage 2.
2. **The unifier.** The rule in the code that both checkers share. Check: the program above is accepted by both, each attack is a test, in the crate [the soundness board](../../design/soundness/the-soundness-board.md) places one, and every verdict of `/std` is the one it was.

## Verification and retirement

Each stage's check holds, and the arm's own rules are no weaker over a variable. The specification is retired with the decision stating what a record literal is solved by.
