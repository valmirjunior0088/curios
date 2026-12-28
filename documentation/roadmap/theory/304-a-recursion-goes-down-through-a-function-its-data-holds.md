# A recursion goes down through a function its data holds

**Not refined yet.** A type whose case holds a function that answers the type again, a tree with one branch for each number, can be declared and built, and a recursion down such a branch is not shown to end. So nothing is proved by induction over programs, strategies or orders kept as data. **It waits for a consumer**: no file of `/std` or `programs/` declares such a type, and nobody is known to need one.

## What is missing

Run on 2026-12-27, over

```curios
induct T: Type | leaf() | node(f: (Nat) -> T) end
induct Fin: (T) -> Prop | end_(): (T/leaf()) | all(f: (Nat) -> T, each: (n: Nat) -> Fin(f(n))): (T/node(f)) end
def fin(t: T) -> Fin(t) => match t | leaf() => Fin/end_() | node(f) => Fin/all(f, (n) => fin(f(n))) end;
```

`fin` is refused, "`fin` is not shown to end, and no value of what it answers, `Fin(t)`, was found", though it is true. With `node(f: T)`, `each: Fin(f)` and `fin(f)` it is accepted. A function over `T` that answers a number is accepted too, and stands folded in a type, so no proof computes with it.

A program that only runs is refused as well, where its answer is of a type its caller chooses. Run on 2026-12-28 at `152bb404ae`: over `induct Ask(A: Type): Type | done(A) | ask(Str, (Str) -> Ask(A)) end`, the fold every such type has, `def fold(@A: Type, @B: Type, p: Ask(A), done: (A) -> B, ask: (Str, (Str) -> B) -> B) -> B`, is refused, "no value of what it answers, `B`, was found". With `ask(Str, Ask(A))` it is accepted. What makes it stand is a parameter of type `B` that nothing reads.

## Known

- **The refusal is a rule, with its reason.** A function a datum holds is a leaf of [the size order](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md), since a function that loops may have built it: with `def wrap(n: Nat) -> T => T/node((k) => wrap(n));`, a walk down `wrap(0)` never returns.
- **What the rule keeps is a word, as far as is known.** No proof of `False` is known that it keeps out. A `walk` shown to end would loop on a tree a loop built, as `def at(g: (Nat) -> Nat) -> Nat => g(0);` is shown to end and loops on a `g` that does.
- **A proof handed in beside the tree goes round it.** A walk that takes `h: Fin(t)` as well goes down by `each`, and proves the induction, for whoever builds each tree with its `Fin`.
- **The narrow rule is the one to weigh.** What a function answers is below the case that holds it where the function answers the family being declared, or one declared with it. Not whatever it answers: over `c(f: (P: Prop) -> (P) -> P)`, `f` at a proposition about the family hands the value back as smaller than itself.
- **Peers.** F\* had the wide rule, proved `False` by it twice ([2069](https://github.com/FStarLang/FStar/issues/2069), [2954](https://github.com/FStarLang/FStar/pull/2954)), and narrowed it to this one. Rocq counts an application of a smaller term as smaller ([its reference](https://rocq-prover.org/doc/v9.1/refman/language/core/inductive.html)), and has no definition that loops, which is what our reason rests on. Lean has both, and asks of a loop only [that its type has a value](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/).

## Open

- Whether any proof of `False` descends through a function a loop built. Both checkers would accept more, so a charter of its own in [the hunts' queue](../soundness/000-charters.md) comes with it.
- What `total` is worth to its reader where the function may loop on a value a loop built, and whether the decision states it so.

## What releases it, and what ends it

A program that needs it, written down here with what stands in its place. The specification is then refined, and retired with the decision's paragraph on the leaf restated, or with the reason the rule stays.
