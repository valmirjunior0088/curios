# An arm on an equation reads one side for the other

**A proof that two terms are equal moves nothing by a match where neither is a variable.** `match e | refl() => … end` over `e: Eq()(f(n), g(n))` types its arm at the goal as it stood, so the author writes the transport and its motive by hand, a copy of the goal with a variable where the equated term was. The certifier takes the term that would have moved it, and the elaborator writes it nowhere. **Its next step is a delivery**, stage 1.

## What is wrong today

An arm learns from its scrutinee's indices by solving a variable ([An arm is checked in a context specialized by index inversion](../../design/theory/an-arm-is-checked-in-a-context-specialized-by-index-inversion.md)), so an equation with none to solve teaches it nothing:

- **Between two stuck terms the goal keeps both.** Under `e: Eq()(f(n), g(n))` the arm's goal `Eq()(h(f(n)), h(g(n)))` is unmoved, and `v: Vec(Nat, f(n))` is refused where `Vec(Nat, g(n))` is asked. Where the body needs nothing of it the lint says "this match decides nothing its body reads".
- **Where one side holds the other the goal grows.** Under `e: Eq()(n, f(n))`, and under the same equation turned around, the variable `n` is solved at a value that holds it, and `Eq()(h(f(n)), h(n))` is asked at `h(f(f(n)))` and `h(f(n))`.
- **So `/std` writes each motive by hand.** It applies `Eq/subst` 255 times outside its tests. Put one for one as `match p | refl() => b end`, 178 of them are taken by the rule below.
- **A motive that carries a proof is written over a function.** At six sites, `Bytes/drop/again` and `window`, `Str`, `Str/At` and twice in `Str/search`, the goal holds a proof whose type names the moved term, so the motive is a function of that proof and the transport is applied to it, the convoy.

## What is known

By probes on standard input with both checkers, and by a prototype that took the whole of `/std`:

- **The generalization is accepted.** `((x: Nat, e: Eq()(x, g(n)), v: Vec(Nat, x)) => match e | refl() => v end)(f(n), e, v)`, the function's answer stated, is a variable scrutinee's match inside a function, applied where it stands. It is taken at a proposition and at data, where one side holds the other, and around a recursive call, whose descent is read through the application.
- **It leaves nothing in the program.** Erased, it computes the left side as today's match does and nothing of the right, and the optimized CPS keeps neither.
- **What is moved is one side, and the body keeps the other.** With both sides made variables a body that calls a lemma at `f(n)` is refused, since the arm's goal then names neither.
- **A literal search misses a recursion.** In `| m + 1 => let refl() = same(m + 1); …` the goal's `m + 1` is the intrinsic sum and the source's is a call of `Add`'s method. Reading only what is spelled alike takes 158 of `/std`'s 255 transports; comparing the parts that share the index's head by conversion takes 178, the 158 among them.
- **No match written today is moved.** Over `/std`, its tests and the corpus, no accepted match on an equation has a goal the rule changes.
- **A proof is bound again with nothing to show.** Two proofs of one proposition are one value ([Prop is strict, proof-irrelevant and definitionally K](../../design/theory/prop-is-strict-proof-irrelevant-and-definitionally-k.md)), so the goal restated over a proof bound beside the moved term, and applied to the proof it replaced, is the goal.

## Goal

In the arm `refl()` of a match on `e: Eq()(s, t)`, and after `let refl() = e;`, the goal names `s` where it named `t`, whatever the two are, as `Eq/subst(P, e, …)` is given `P(s)` where `P(t)` is asked. The elaborator writes the match as the function above and the certifier gains no rule.

## Settled

- **The elaborator's alone.** The certifier checks an application and a match on variables. No equation is recorded under a stuck term: the decision on inversion rejects any stuck expression as a key, two such equations chasing each other, and that stands.
- **Written in place.** No declaration is generated for it, so the descent, the universe levels and the names of the declaration it stands in are read where they are.
- **What a variable solves today is solved still.** The function is written only where each variable of the scope the case solves without it is solved with it. So under `e: Eq()(n, f(n))` the goal's `f(n)` reads `n`, and under `e: Eq()(f(n), n)` its `n` reads `f(n)` as today, which `Eq/sym(e)` turns around.
- **The goal moves and no local does** (the user, 2026-12-13). A local keeps the type it was given, so what the arm computes from it and from a lemma still meets it. A hypothesis wanted at the other side is transported by its author. An arm that hands back a hypothesis at `t` as its whole answer is therefore refused, the match having taught it nothing.
- **The right side is read as the left** (the user, 2026-12-13), the direction `Eq/subst` moves a goal in, whatever the sides are, a literal among them; the other is `match Eq/sym(e)`.
- **The side moves whole.** Where both sides are one constructor of two stuck parts, the parts are not moved apart.
- **An occurrence is found by its head and held by conversion** (the user, 2026-12-14, in place of "as written and as it reduces"). Each part of the goal outside its binders that has the index's head is compared with the index, read through the variables the arms in force refine, by the elaborator's conversion, which commits no metavariable. Lean finds one so ([`kabstract`](https://lean-lang.org/doc/api/Lean/Meta/KAbstract.html)). The goal is not opened to look for one, which is where Agda's `with` spends its time.
- **A proof standing in the goal whose type names the index is bound again** beside it, and handed to the function as it stood.
- **Where nothing can be moved the arm is checked as today**: at a goal not known yet, at a goal that does not name the side, and where the goal restated is not well typed. A refusal by the budget is no such case and is reported.
- **A report in an arm names neither of the function's two binders**, the side and the equation. A proof bound again is listed as any binder no source names is.
- **A motive left `?` stays as it is**, the match on the equation being the form that binds a proof again.
- **No syntax of its own.** A `match` and a `let refl() = e;` already say what is meant.

## Weighed against it

- **A motive inferred for `Eq/subst` and no more.** It leaves the convoys, and a local whose type names the side is transported by a call of its own.
- **The proofs in scope moved with the goal.** It is nearer to what a solved variable does, and a hypothesis moved to `s` no longer meets a lemma the arm calls at `t`. No site of `/std` asks for it, and it can be added where one does.
- **Both sides made one variable.** It favours neither, and the arm's own terms then fit neither, as measured above.
- **A `rewrite` form**, as Agda's, Idris's and Lean's tactic: a second spelling of what a match on the equation says.
- **A generated function**, as Agda's `with`, Idris's `case` and Equations' `with` each make one: a declaration no reader wrote, which a recursion through it must be judged with.

## Peers

Rocq's Program writes every match as a function of the equation between the scrutinee and its pattern, applied to `eq_refl` ([Program](https://rocq-prover.org/doc/master/refman/addendum/program.html)). Lean finds a match's motive by abstracting the discriminants in the goal, generalizes the context's types by default and hands the equation over under `match h :` ([Pattern Matching](https://lean-lang.org/doc/reference/4.35.0/Terms/Pattern-Matching/)); its `rw` stops where the term stands in a proof's type, "motive is not type correct". Agda's `rewrite` is a `with` on the equation's left side and the equation, a generated function over the goal's normal form, and its manual states the ill-typed abstractions and the cost of the normal form ([With-Abstraction](https://agda.readthedocs.io/en/latest/language/with-abstraction.html)). Idris 2 abstracts the goal for `rewrite … in` ([Propositional Equality](https://idris2.readthedocs.io/en/latest/proofs/propositional.html)). What Curios has beside them is that a proof in the goal is bound again with nothing to show.

## Stages

1. **A match on an equation is written as the function.** Check: each shape under *What is wrong today* is accepted by both checkers, and so is the recursion the literal search misses; the arm of an equation between two other terms moves nothing, a local at `t` stays at `t`, and no variable solved today is lost; a goal left `?` in a moved arm names neither binder of the function; a transport of data keeps nothing of it at the optimized CPS.
2. **`/std` drops the motives the arm states.** Every site that can be a match, the six convoys and `Map/digits`' among them. `Eq/subst` stays where the goal does not show the term. Check: `/std`, its tests and the corpus check with no lint, and each checker's time over `/std` is read after.

## Verification and retirement

Each stage's check. The decision on inversion and `documentation/language.md` state what an arm on an equation reads, the two specifications that cite this one cite the decision instead, and this file is deleted.
