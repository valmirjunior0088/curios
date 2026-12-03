# An equation with a record literal is solved by its fields

This is an incompleteness, and a quiet one: a proof that a record literal equals a term that is no literal is taken apart, accepted, and teaches nothing, so a true equation is refused further on and no report says that the step before it taught nothing.

**Its next step is a delivery, stage 2.**

## What is wrong today

- **A literal against a call solves nothing.** Over `g: (Nat) -> {Nat, Nat}`, `c`, `m` and `n` of `Nat` and `h: Eq()((m, n), g(c))`, `let refl() = h` is accepted, and `Eq/refl()` at `Eq()(m, g(c).0)` after it is refused as a mismatch, `` inferred: `Eq(@Nat)(m, m)` ``. With a variable `p: {Nat, Nat}` in place of `g(c)`, the same step and the same proof are accepted. A struct literal, a literal nested in another and either orientation of the equation are refused alike, each checked on standard input over the code of `340eb7ec8`.
- **A literal against a variable it cannot be solved to solves nothing.** Over `p: {Nat, Nat}` and `h: Eq()(p, (p.0, 5))`, `let refl() = h` is accepted and `Eq/refl()` at `Eq()(p.1, 5)` after it is refused: `p` is no solution of a literal that reads it, and the literal is not taken apart.
- **Inversion takes a literal apart against another literal alone** (`decompose`, `curios-analysis/src/invert.rs`), and solves a variable or a field read whole ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)); every other equation stands aside and specializes nothing. What a program writes instead is `Eq/cong((p) => p.0, h)` for each field; no program in the tree is written around it.

## Settled

- **The rule is Agda's `EtaExpandEquation`** ([Agda's unifier](https://github.com/agda/agda/blob/master/src/full/Agda/TypeChecking/Rules/LHS/Unify.hs)). Where one side of an equation is a tuple or structure literal, the rules that stand leave it undecided, and a lookup types the other side at the literal's record — a tuple type of the literal's arity, or the structure it names — the equation is one per slot: the literal's field against the other side's projection at that slot, a hidden field among them. Each is then solved, set aside or a clash by the rules that stand. Solution, a field read's solution and the cycle rule are tried first, as Agda tries its solution and injectivity rules before it, so `p ~ (q, 1)` still solves `p`, `p ~ ((p, 1), 2)` still clashes, and `p ~ (p.0, 5)` solves `p.1` to `5`.
- **It is conversion's line.** Conversion compares a literal with a side a lookup types at the literal's own type, and no rule takes a literal's eta by its shape (`curios-cert/src/certifier/convert.rs`), so the unifier takes apart what conversion's eta does, and writes no projection of a side whose type is no such record.
- **The lookup is the judge's.** Each checker reads a neutral's type by its own lookup (`synth_neutral`, in `curios-cert` and in `curios-elab`), which `Judge` hands the unifier.
- **Every record a literal's eta opens is taken apart**: a tuple; a structure whatever its representation's visibility, which injectivity between two literals reads already; and one not yet judged, at which conversion takes a literal's eta.
- **Each slot is read at the record the lookup reads**: the literal's field against the projection is an equation at that record's entry for the slot, naming the slots before it the entry's type names, so a solution waits on them as one under any decomposition waits ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)).
- **It ends**: each step takes a strictly smaller part of the literal, and the other side is projected and never taken apart.
- **Both checkers read the one unifier**, so a wrong solution is admitted by both. The questions about an arm's field equations that [the soundness findings](../soundness/000-findings.md) hold as uncertain are about solutions of the kind the rule adds where a literal's field is a field read. This waits on none of them, and its attacks cover each where it adds to it.
- **An equation left undecided is told by the judgment trace** ([A verdict is read as the tree of questions that reached it](../tooling/102-a-verdict-is-read-as-the-tree-of-questions-that-reached-it.md)), which records inversion's outcome as one of its nodes; a match that teaches nothing keeps its arm mandatory, as it does today.

## Stages

2. **The rule.** The step in the code both checkers share, with the lookup it reads. Check: the programs above are accepted by both checkers, and each attack is a test, in the crate [the soundness board](../../design/soundness/the-soundness-board.md) places one: a hidden field before a plain one read at its own slot, a literal against a side of another record, a variable reaching its own field through what is in force, a clash only where two values are apart, a field at a sort held to it, and two proofs of one proposition taken for one. One admitted at `False` is a ticket before anything else. Every verdict of `/std` is the one it was.

## Verification and retirement

Each stage's check holds, and the arm's own rules are no weaker over a variable. The specification is retired with [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) stating what a record literal is solved by.
