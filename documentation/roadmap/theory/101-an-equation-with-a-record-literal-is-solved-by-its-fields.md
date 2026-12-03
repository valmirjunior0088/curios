# An equation with a record literal is solved by its fields

This is an incompleteness, and a quiet one: a proof that a record literal equals a term that is no literal is taken apart, accepted, and teaches nothing, so a true equation is refused further on and no report says that the step before it taught nothing.

**Its next step is its retirement.**

## Settled

- **The rule is Agda's `EtaExpandEquation`** ([Agda's unifier](https://github.com/agda/agda/blob/master/src/full/Agda/TypeChecking/Rules/LHS/Unify.hs)). Where one side of an equation is a tuple or structure literal, the rules that stand leave it undecided, and a lookup types the other side at the literal's record — a tuple type of the literal's arity, or the structure it names — the equation is one per slot: the literal's field against the other side's projection at that slot, a hidden field among them. Each is then solved, set aside or a clash by the rules that stand. Solution, a field read's solution and the cycle rule are tried first, as Agda tries its solution and injectivity rules before it, so `p ~ (q, 1)` still solves `p`, `p ~ ((p, 1), 2)` still clashes, and `p ~ (p.0, 5)` solves `p.1` to `5`.
- **It is conversion's line.** Conversion compares a literal with a side a lookup types at the literal's own type, and no rule takes a literal's eta by its shape (`curios-cert/src/certifier/convert.rs`), so the unifier takes apart what conversion's eta does, and writes no projection of a side whose type is no such record.
- **The lookup is the judge's.** Each checker reads a neutral's type by its own lookup (`synth_neutral`, in `curios-cert` and in `curios-elab`), which `Judge` hands the unifier.
- **Every record a literal's eta opens is taken apart**: a tuple; a structure whatever its representation's visibility, which injectivity between two literals reads already; and one not yet judged, at which conversion takes a literal's eta.
- **Each slot is read at the record the lookup reads**: the literal's field against the projection is an equation at that record's entry for the slot, naming the slots before it the entry's type names, so a solution waits on them as one under any decomposition waits ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)).
- **It ends**: each step takes a strictly smaller part of the literal, and the other side is projected and never taken apart.
- **Both checkers read the one unifier**, so a wrong solution is admitted by both. The questions about an arm's field equations that [the soundness findings](../soundness/000-findings.md) hold as uncertain are about solutions of the kind the rule adds where a literal's field is a field read. This waits on none of them, and its attacks cover each where it adds to it.
- **An equation left undecided is told by the judgment trace** ([A verdict is read as the tree of questions that reached it](../tooling/102-a-verdict-is-read-as-the-tree-of-questions-that-reached-it.md)), which records inversion's outcome as one of its nodes; a match that teaches nothing keeps its arm mandatory, as it does today.

## Verification and retirement

Each stage's check holds, as the tests the stages landed show — `curios`'s `tests::rules::inversion`, `curios-analysis`'s driven `forcing` — and every verdict of `/std` is the one it was; the arm's own rules are no weaker over a variable. The specification is retired with [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) stating what a record literal is solved by.
