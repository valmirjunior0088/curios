# An arm on an equation reads one side for the other

**A proof that two terms are equal moves nothing by a match where neither is a variable.** `match e | refl() => … end` over `e: Eq()(f(n), g(n))` types its arm at the goal as it stood, so the author writes the transport and its motive by hand, a copy of the goal with a variable where the equated term was. The certifier takes the term that would have moved it, and the elaborator writes it nowhere. **Its next step is a delivery**, stage 1.

## What is wrong today

An arm learns from its scrutinee's indices by solving a variable ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)), so an equation with none to solve teaches it nothing:

- **Between two stuck terms the goal keeps both.** Under `e: Eq()(f(n), g(n))` the arm's goal `Eq()(h(f(n)), h(g(n)))` is unmoved, and `v: Vec(Nat, f(n))` is refused where `Vec(Nat, g(n))` is asked. Where the body needs nothing of it the lint says "this match decides nothing its body reads".
- **Where one side holds the other the goal grows.** Under `e: Eq()(n, f(n))`, and under the same equation turned around, the variable `n` is solved at a value that holds it, and `Eq()(h(f(n)), h(n))` is asked at `h(f(f(n)))` and `h(f(n))`.
- **So `/std` writes each motive by hand.** It applies `Eq/subst` 252 times outside its tests. At 237 of them the goal alone gives the motive, the new side's occurrences abstracted, and at the other 15 the proof transported gives it.
- **A motive that carries a proof is written over a function.** At seven, `Bytes/drop/again` and `window`, `Map/digits`, `Str`, `Str/At` and twice in `Str/search`, the goal holds a proof whose type names the moved term, so the motive is a function of that proof and the transport is applied to it, the convoy. The elaborator finds the plain motive there, as `Eq/subst((x: Bytes) => ?, e, p)` shows, and refuses it, "inferred: `Holds(k <= Bytes/length(Bytes/slice(b, 0, Bytes/length(b))))`, expected: `Holds(k <= Bytes/length(x))`", the proof inside it being the one written at the old side.

## What is known

By probes on standard input, with both checkers:

- **The generalization is accepted.** `((x: Nat, e: Eq()(x, g(n)), v: Vec(Nat, x)) => match e | refl() => v end)(f(n), e, v)`, the function's answer stated, is a variable scrutinee's match inside a function, applied where it stands. It is taken at a proposition and at data, where one side holds the other, and around a recursive call, whose descent is read through the application at data as at a proof.
- **It leaves less in the program than the transport does.** Erased, it is the value handed on beside the moved term's computation, read by nothing. `Eq/subst` computes both sides, builds its motive and calls a function. The optimized CPS of a program that runs each keeps neither (`curios wonder --stage anf` and `--stage cps-optm`).
- **One function serves every family.** A match on `v: Vector(Nat)(f(n))` refuses `P(0)` for `P(f(n))` in its `nil` arm, and `go(f(n), v)` is accepted, over `let go: (x: Nat, v: Vector(Nat)(x)) -> P(x) = (x, v) => match v | … end;`: each arm solves `x` at its own target. Handed `e: Eq()(f(n), x)` beside them, applied to `Eq/refl()`, its arms hold the equation as a proof, which is what [the specification of the index equations](../arithmetic/105-an-arm-is-handed-the-index-equations-no-variable-solves.md) asks for.
- **What is moved is one side, and the body keeps the other.** With `g(n)` alone made a variable, the arm solves it at `f(n)` and a body that calls a lemma at `f(n)` fits. With both sides made variables the same body is refused, "inferred: `P(f(n))`", since the arm's goal then names neither.
- **`/std` moves goals and no hypothesis.** Each of its 252 transports moves the goal it stands at, what it is given standing at its own type; two carry data, both a frame of `Tui/Session`, and the rest a proof.
- **The elaborator abstracts a term already.** A solution is abstracted over each argument of its metavariable that is no variable, at that argument as written and as it reduces (`abstract_occurrences`, `curios-elab/src/convert.rs`), and a match on an expression reads the goal with the case in the expression's place (`goal_at`, `curios-core/src/term/shape.rs`).
- **A proof is bound again with nothing to show.** Two proofs of one proposition are one value ([Prop is strict, proof-irrelevant and definitionally K](../../design/theory/prop-is-strict-proof-irrelevant-and-definitionally-k.md)), so the goal restated over a proof bound beside the moved term, and applied to the proof it replaced, is the goal.

## Goal

In the arm `refl()` of a match on `e: Eq()(s, t)`, and after `let refl() = e;`, the goal names `s` where it named `t`, whatever the two are, as `Eq/subst(P, e, …)` is given `P(s)` where `P(t)` is asked. So is the goal of a match on any family whose scrutinee's index no variable solves, at each arm's own target. The elaborator writes the match as the function above and the certifier gains no rule.

## Settled

- **The elaborator's alone.** The certifier checks an application and a match on variables. No equation is recorded under a stuck term: [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) rejects any stuck expression as a key, two such equations chasing each other, and that stands.
- **Written in place.** No declaration is generated for it, so the descent, the universe levels and the names of the declaration it stands in are read where they are.
- **What a variable solves is solved as it is.** The function is written where no variable is solved, or where the one solved stands in its own value. So under `e: Eq()(n, f(n))` the goal's `f(n)` reads `n`, and under `e: Eq()(f(n), n)` its `n` reads `f(n)` as today, which `Eq/sym(e)` turns around.
- **The goal moves and no local does** (decided by the user on 2026-12-13). A local keeps the type it was given, so what the arm computes from it and from a lemma still meets it. A hypothesis wanted at the other side is transported by its author, or returned as the function's argument.
- **The right side is read as the left** (decided by the user on 2026-12-13, with the point before it), the direction `Eq/subst` moves a goal in, and the other is `match Eq/sym(e)`. It is the order inversion solves the two indices in: `refl()`'s variable is solved at `s`, and the equation left over is `t`'s.
- **An equation first, and then every family** (decided by the user on 2026-12-13). What is abstracted is each index whose equation inversion leaves standing, so the second asks no other writer; an arm whose body was written for the goal as it stood could be refused by it, which a count over `/std` and the corpus says before it lands.
- **An occurrence is the index as written and as it reduces**, as a solution is abstracted today (`abstract_occurrences`). At 237 of the 252 sites that finds the motive the author wrote. The goal is not opened to look for one, which is where Agda's `with` spends its time.
- **A proof standing in the goal whose type names the index is bound again** beside it, and handed to the function as it stood.
- **Where the goal is not known the arm is checked as today.** A match reached with no goal to abstract, its type the arms' own, has nothing to move.
- **A report in an arm says nothing new.** Every arm solves the function's variable, so the goal prints at `s`, or at the arm's target, and no name the author did not write is in scope.
- **A motive left `?` stays as it is.** `Eq/subst((x: Bytes) => ?, e, p)` at a goal that holds a proof is refused today and stays so, the match on the equation being the form that binds it again.
- **No syntax of its own.** A `match` and a `let refl() = e;` already say what is meant.

## Weighed against it

- **A motive inferred for `Eq/subst` and no more.** It serves the 245 and leaves the seven, and a local whose type names the side is transported by a call of its own.
- **The proofs in scope moved with the goal.** It is nearer to what a solved variable does, and a hypothesis moved to `s` no longer meets a lemma the arm calls at `t`. No site of `/std` asks for it, and it can be added where one does.
- **Both sides made one variable.** It favours neither, and the arm's own terms then fit neither, as measured above.
- **A `rewrite` form**, as Agda's, Idris's and Lean's tactic: a second spelling of what a match on the equation says.
- **A generated function**, as Agda's `with`, Idris's `case` and Equations' `with` each make one: a declaration no reader wrote, which a recursion through it must be judged with.

## Peers

Rocq's Program writes every match as a function of the equation between the scrutinee and its pattern, applied to `eq_refl` ([Program](https://rocq-prover.org/doc/master/refman/addendum/program.html)). Lean finds a match's motive by abstracting the discriminants in the goal, generalizes the context's types by default and hands the equation over under `match h :` ([Pattern Matching](https://lean-lang.org/doc/reference/4.35.0/Terms/Pattern-Matching/)); its `rw` stops where the term stands in a proof's type, "motive is not type correct". Agda's `rewrite` is a `with` on the equation's left side and the equation, a generated function over the goal's normal form, and its manual states the ill-typed abstractions and the cost of the normal form ([With-Abstraction](https://agda.readthedocs.io/en/latest/language/with-abstraction.html)). Idris 2 abstracts the goal for `rewrite … in` ([Propositional Equality](https://idris2.readthedocs.io/en/latest/proofs/propositional.html)). What Curios has beside them is that a proof in the goal is bound again with nothing to show.

## Stages

1. **A match on an equation is written as the function.** At a known goal, the proofs standing in it bound again. Check: each shape under *What is wrong today* is accepted by both checkers, the one whose side holds the other over `Eq()(n, f(n))`, with the controls that the arm of an equation between two other terms moves nothing and that a local at `t` stays at `t`; the program emitted for a transport of data keeps nothing of it at the optimized CPS.
2. **`/std` drops the motives the arm states.** Each site whose arm reads better than its transport, the seven among them. Check: `/std`, its tests and the corpus check, and each checker's time over `/std` is read after.
3. **Every family's match is written so.** Its first step is the count: each match of `/std`, its tests and the corpus whose scrutinee has an index no variable solves and whose goal names it, and the arms among them the moved goal refuses. Check: the `Vector` above is accepted, and each arm whose verdict moves is named and argued; one the count shows to be better as it stood is brought to the user before the stage lands.

## Verification and retirement

Each stage's check. [An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md) and `documentation/language.md` state what an arm on an equation reads, and this file is deleted. [An arm is handed the index equations no variable solves](../arithmetic/105-an-arm-is-handed-the-index-equations-no-variable-solves.md) writes its transports by what this builds.
