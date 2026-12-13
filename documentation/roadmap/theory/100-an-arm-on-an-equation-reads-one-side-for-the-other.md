# An arm on an equation reads one side for the other

**A proof that two terms are equal moves nothing by a match where neither is a variable.** `match e | refl() => … end` over `e: Eq()(f(n), g(n))` types its arm at the goal as it stood, so the author writes the transport and its motive by hand, a copy of the goal with a variable where the equated term was. The certifier takes the term that would have moved it, and the elaborator writes it nowhere. Its next step is refinement: the questions under *Open*.

## What is wrong today

An arm learns from its scrutinee's indices by solving a variable ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)), so an equation with none to solve teaches it nothing:

- **Between two stuck terms the goal keeps both.** Under `e: Eq()(f(n), g(n))` the arm's goal `Eq()(h(f(n)), h(g(n)))` is unmoved, and `v: Vec(Nat, f(n))` is refused where `Vec(Nat, g(n))` is asked. Where the body needs nothing of it the lint says "this match decides nothing its body reads".
- **Where one side holds the other the goal grows.** Under `e: Eq()(f(n), n)` the variable `n` is solved at a value that holds it, and `Eq()(h(f(n)), h(n))` is asked at `h(f(f(n)))` and `h(f(n))`.
- **So `/std` writes each motive by hand.** It applies `Eq/subst` 252 times outside its tests. At 237 of them the goal alone gives the motive, the new side's occurrences abstracted, and at the other 15 the proof transported gives it.
- **A motive that carries a proof is written over a function.** At seven, `Bytes/drop/again` and `window`, `Map/digits`, `Str`, `Str/At` and twice in `Str/search`, the goal holds a proof whose type names the moved term, so the motive is a function of that proof and the transport is applied to it, the convoy. The elaborator finds the plain motive there, as `Eq/subst((x: Bytes) => ?, e, p)` shows, and refuses it, "inferred: `Holds(k <= Bytes/length(Bytes/slice(b, 0, Bytes/length(b))))`, expected: `Holds(k <= Bytes/length(x))`", the proof inside it being the one written at the old side.

## What is known

By probes on standard input, with both checkers:

- **The generalization is accepted.** `((x: Nat, e: Eq()(x, g(n)), v: Vec(Nat, x)) => match e | refl() => v end)(f(n), e, v)`, the function's answer stated, is a variable scrutinee's match inside a function, applied where it stands. It is taken at a proposition and at data, where one side holds the other, and around a recursive call, whose descent is read through the application at data as at a proof.
- **It leaves less in the program than the transport does.** Erased, it is the value handed on beside the moved term's computation, read by nothing. `Eq/subst` computes both sides, builds its motive and calls a function. The optimized CPS of a program that runs each keeps neither (`curios wonder --stage anf` and `--stage cps-optm`).
- **The elaborator abstracts a term already.** A solution is abstracted over each argument of its metavariable that is no variable, at that argument as written and as it reduces (`abstract_occurrences`, `curios-elab/src/convert.rs`), and a match on an expression reads the goal with the case in the expression's place (`goal_at`, `curios-core/src/term/shape.rs`).
- **A proof is bound again with nothing to show.** Two proofs of one proposition are one value ([Prop is strict, proof-irrelevant and definitionally K](../../design/theory/prop-is-strict-proof-irrelevant-and-definitionally-k.md)), so the goal restated over a proof bound beside the moved term, and applied to the proof it replaced, is the goal.

## Goal

In the arm `refl()` of a match on `e: Eq()(s, t)`, and after `let refl() = e;`, the goal and the locals the arm reads name one side where they named either, whatever `s` and `t` are. The elaborator writes the arm as the function above and the certifier gains no rule.

## Settled

- **The elaborator's alone.** The certifier checks an application and a match on variables. No equation is recorded under a stuck term: [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) rejects any stuck expression as a key, two such equations chasing each other, and that stands.
- **Written in place.** No declaration is generated for it, so the descent, the universe levels and the names of the declaration it stands in are read where they are.
- **What a variable solves is solved as it is.** The function is written where no variable is solved, or where the one solved stands in its own value.
- **No syntax of its own.** A `match` and a `let refl() = e;` already say what is meant.

## Open

- **Which terms are occurrences.** The side as written and as it reduces, as a solution is abstracted today; or the goal opened to look for one, which finds what a definition hides and is where Agda's `with` spends its time.
- **Which locals are taken again.** Every proof whose type names the side, and whether data is: a local taken again is another variable in the arm, so a guard or an equation that names the first says nothing of it, what Lean's `generalizing` shows of a Boolean.
- **Which side stays** where neither is a variable, the arm reading the equation left to right or at whichever side the goal names.
- **Whether only `Eq` is read so**, or every family whose index no variable solves, as a `Vec(Nat, f(n))` matched at `cons` is.
- **What a report says in the arm**: the locals under the author's names, and a goal at the side that stays.
- **What becomes of a motive left `?`**, whether the check of its solution binds a proof again by the same writer.

## Weighed against it

- **A motive inferred for `Eq/subst` and no more.** It serves the 245 and leaves the seven, and a local whose type names the side is transported by a call of its own.
- **A `rewrite` form**, as Agda's, Idris's and Lean's tactic: a second spelling of what a match on the equation says.
- **A generated function**, as Agda's `with`, Idris's `case` and Equations' `with` each make one: a declaration no reader wrote, which a recursion through it must be judged with.

## Peers

Rocq's Program writes every match as a function of the equation between the scrutinee and its pattern, applied to `eq_refl` ([Program](https://rocq-prover.org/doc/master/refman/addendum/program.html)). Lean finds a match's motive by abstracting the discriminants in the goal, generalizes the context's types by default and hands the equation over under `match h :` ([Pattern Matching](https://lean-lang.org/doc/reference/4.35.0/Terms/Pattern-Matching/)); its `rw` stops where the term stands in a proof's type, "motive is not type correct". Agda's `rewrite` is a `with` on the equation's left side and the equation, a generated function over the goal's normal form, and its manual states the ill-typed abstractions and the cost of the normal form ([With-Abstraction](https://agda.readthedocs.io/en/latest/language/with-abstraction.html)). Idris 2 abstracts the goal for `rewrite … in` ([Propositional Equality](https://idris2.readthedocs.io/en/latest/proofs/propositional.html)). What Curios has beside them is that a proof in the goal is bound again with nothing to show.

## Stages

1. **The arm is written as the function.** At a goal and at every proof in scope whose type names the side. Check: each shape under *What is wrong today* is accepted by both checkers, with a control that the arm of an equation between two other terms moves nothing; the program emitted for a transport of data keeps nothing of it at the optimized CPS.
2. **`/std` drops the motives the arm states.** Each site whose arm reads better than its transport, the seven among them. Check: `/std`, its tests and the corpus check, and each checker's time over `/std` is read after.

## Verification and retirement

Each stage's check. [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) and `documentation/language.md` state what an arm on an equation reads, and this file is deleted. [An arm is handed the index equations no variable solves](../arithmetic/105-an-arm-is-handed-the-index-equations-no-variable-solves.md) writes its transports by what this builds.
