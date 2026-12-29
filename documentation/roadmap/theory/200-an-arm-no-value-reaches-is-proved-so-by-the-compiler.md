# An arm no value reaches is proved so by the compiler

A match must spell out an arm that no value reaches, where the reason is that the arm's facts make a value smaller than itself: `s.t` is `node(s)`, or `a.t` is `node(b)` beside `b.t` is `node(a)`. A false claim written in such an arm is told "budget spent", and not that the arm is never taken. Nothing false is accepted, a way round exists, and nobody is known to have met it. The compiler finds the circle, writes the proof that nothing reaches the arm, and the certifier checks it as it checks any other. **Its next step is stage 1**, the declaration that proof stands in.

## What is wrong today

Run on 2026-12-29 at `6090e0d8b2`, over `struct S(A: Type): Type { q: Nat, t: A }` and `induct T: Type | leaf() | node(S(T)) end`:

- **The arm is asked for.** With `h: (r: S(T)) -> Eq()(s, r)`, `match s.t | leaf() => 0 | node(r) => match h(r) end end` is told "missing arm". Control: `match h end` over `h: Eq()(t, T/node(S { q = 0, t = t }))` is accepted, the unifier's rule reading one variable in its own value.
- **A claim in it spends the budget**, `Eq()(size(s.t), 7)` by `Eq/refl()`, over `def size(t: T) -> Nat => match t | leaf() => 0 | node(r) => size(r.t) + 1 end;`. That two facts leading to one another are followed without end is [Facts that lead round come to an end wherever the circle runs](../soundness/204-facts-that-lead-round-come-to-an-end.md)'s; that nothing reaches the arm is said here.

## Context

- **The place is there.** A leaf no arm reaches is asked of the prover at `False`, which writes a proof from the facts; the arm is written into the match and certified as one a reader wrote (`unreached`, `curios-elab/src/elaborate/matrix.rs`). It refutes by arithmetic alone.
- **One pattern proves every circle tried**, by hand: a variable, a field, a pair's half, a function's answer, a list's element, two facts that lead to one another, over a parameter and over an index. The recursion takes the value apart along the circle, carries each equation over to the part it comes back to, and calls itself there. A circle through no smaller step is refused, and so is the pattern over the equation that proved `False`, by its levels.
- **A recursion is a declaration**, never a term, and the elaborator makes none of its own. A name is one a programmer wrote or a witness's (`Global`).
- [The unifier's rules leave the certifier](../soundness/203-the-unifiers-rules-leave-the-certifier.md) needs the same proof for the same circles, and so the same declaration.

## Goal

An arm whose facts make a value smaller than itself may be left out, and a refused claim in one is told that the arm is never taken. The certifier gains no rule.

## Settled

- **The finder is not trusted.** It joins the arm's equalities into an order, each read with the others withheld and then as the arm's typing reads it, and looks for a round with a smaller step. It may take what a function answers for no larger than the function, since a guess that is wrong gives a proof that does not check.
- **It is asked last**, at a leaf no arm reaches, after the unifier and the arithmetic, so a program that leaves out no arm pays nothing.
- **A proof that does not check is no proof.** The report is today's, and names nothing the compiler wrote.
- **The recursion is a declaration of its own**, held with the one it was written for, named by it and its place among those written for it, stored and dropped with it. It is a proof, so it unfolds to nothing, and no text can name it.
- **A claim is asked about only once it is refused.** Nothing is withheld from an arm a reader wrote, so an arm accepted today is accepted still.

## Rejected

- **A wider rule in the unifier.** It is trusted, one that read what a function answers as no larger than the function proved `False` (`tests::rules::inversion::an_arm_is_owed_where_a_function_may_answer_what_holds_it_cut_down`), and it loses programs accepted today: a value computed under a guard, and a claim in an arm that is written though nothing reaches it.
- **An induction made for each family at its declaration.** Every family pays for what few use, and one that holds itself in a list or a structure needs those containers' as well.
- **A lemma of `/std`.** The recursion is on the family itself, and none states it of every family.
- **A recursion inside a term.** [Only a declaration recurses](../../design/surface/only-a-declaration-recurses.md) says why there is none, and each of its reasons holds here. It rejects a loop the compiler lifts out of its block, which is a loop an author wrote, and says that a proof the compiler writes whole is none.

## Stages

1. **A declaration may hold proofs the compiler wrote for it.** First whether each is an item beside its declaration or a member of the declaration's group, which the stored unit and a recompile decide. Check: the refutation of one field's circle, written so, is certified, stored, read back, and kept or dropped by a recompile as its declaration is; no path reaches it, and `wonder` shows it under its declaration.
2. **The refutation of one equation is written.** Check: over a field, a pair's half, a function's answer and an element, with parameters and an index, the arm may be left out; without the circle it is asked for as today, and so are both arms that proved `False`.
3. **And of several that lead round**, facts of the arms around, equations left standing and values computed under a guard among them. Check: random equations between trees, against an exact answer, leave out no arm a value reaches and lose nothing accepted today.
4. **A refused claim in such an arm is told so.** Check: the claim above names the arm as never taken, and the arm may then be left out.

## Verification and retirement

Each stage's check; `/std` and `programs/` unchanged, and the library's `check` within what it cost. [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) states what the compiler proves of an arm left out, `soundness/203` is restated for the stage this does for it, and this file is deleted.
