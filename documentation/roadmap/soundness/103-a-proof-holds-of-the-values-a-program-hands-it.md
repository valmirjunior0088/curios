# A proof holds of the values a program hands it

**Not refined yet.** This is a bug: a program both checkers accept reads a `Nat` as a `Str`. [Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md) has everything erasure deletes be total, and holds a proof to it by what the proof names: one open in a variable is total whatever the variable stands for. The value a program hands that variable as it runs is read by nothing, so a function, or a value built by one, that the checkers never judged reaches an erased proof, and the erased program skips the proof's divergence and acts on what it claimed.

**Its next step is stage 1, a bounded investigation**: the rule decided below, prototyped, and what it refuses listed, which answers *Open*.

## What is wrong today

Each program is checked with no error at `71596023d`, and the first the same at `aad081116`.

- **A match with no arm on a handed function's result.** `induct Empty: Type end`, `let loop(k: Nat) -> Empty => loop(k);`, `let refute(f: (Nat) -> Empty) -> False => match f(0) end;`, `let cast(@A: Type, @B: Type, p: Eq()(A, B), a: A) -> B => match p | refl() => a end;` and `let forged(f: (Nat) -> Empty) -> Str => cast(match refute(f) end, 5);` beside the tail `print(Str/concat("[", Str/concat(forged(loop), "]")))` print `[]`. With `let boom(f: (Nat) -> Empty) -> Nat => match refute(f) end;` and the tail `print(Nat/to_str(boom(loop)))`, the program ends in "the program reached an arm the compiler had proved unreachable; this is a compiler bug, please report the program".
- **A proof field projected from it.** Over `struct Never: Type { n: Nat, ok: Holds(n < 0) }` and `let never(k: Nat) -> Never => never(k);`, a `refute` written `f(0).ok` gives the same `[]`, with no match at all.
- **The same inside a library call.** `List/get(List/map(xs, f), 0, @at).ok`, under `at: Holds(0 < List/length(xs))`, gives the same `[]`: the function is applied only inside `map`, so no application of it stands in the proof.
- **A function reaching the call through a `Box`.** `forged` handed what `Box/get` answers, the cell holding `loop`, gives the same `[]`, and no term at the call names `loop`.
- **A descent through an applied payload.** Over `induct W: Type | node(next: (Nat) -> W) end`, `let walk(w: W) -> False => match w | node(f) => walk(f(0)) end;` is known to terminate, since an applied payload is graded below its constructor, and `let mk(n: Nat) -> W => W/node((k) => mk(k));` is not. A function answering `match walk(w) end` at any type, run on `mk(0)`, ends in the same refusal. A `struct` holding itself through a family has no such proof: `walk` over a field read applied, `c.add(0)`, or over a structure pattern, is refused as not known to terminate, since an applied field is read no further.
- **No closed term is admitted at `False`.** `refute(loop)`, a record holding it read back, and the same through a value bound first are each refused by both checkers as reaching `loop`. So it is no ticket of [the soundness board](../../../xboard/README.md#a-ticket-is-a-proof-of-false-and-no-witness-states-the-type), which files a checker admitting what its rule should refuse, with no `False` built from it, as a finding.

## Known

- The totality decision rejects "proof totality passing over a proof's arguments", since "a loop folded at an empty type is no postulate a model holds", and makes a proof's arguments parts of it. The value a proof's free variable is bound to as the program runs is no part of it.
- A definition filed `Unfounded` is defined with no value in both checkers: an opaque constant at the type it states, so at a type no total term inhabits it stands for nothing a value can be, and a proof refuting the type is total.
- Strict evaluation makes every value of a type that holds no function one the logic reads: a value that would hold itself panics as it is built. Only a function value can fail to return, or unfold without end.
- [Strict positivity modulo polarity](../../design/theory/strict-positivity-modulo-polarity.md) refuses a `struct` that holds itself through a function's result for its eta, and sends it to an `induct`, on the premise that "its values end, a lazy stream's among them". The size order reads an applied payload of an `induct` below its constructor, which holds of values built finitely and not of one built by general recursion under a lambda.
- Each definition publishes how it applies its function parameters, and both checkers read that at each call (*A call in a callback is graded where its callee applies it*, in the totality decision).
- `/std` and `programs/` hold no family that holds itself through a function's result, and their 94 matches with no arm on a call are each on a named lemma, by reading.

## Decided

- **A proof releases a proposition only from a value** (the user, 2026-12-02). A proposition is taken out of a term, by a projection, an arm or a match with no arm, only where computing the term applies no function the checkers did not judge total, and the size order descends through no applied payload of a family at `Type`. A lemma that needs a function's result takes the result as a value, which the program computes before it, so a function that does not return stops the program there. Route 1 of the totality decision is then closed where the proposition is released, and not only where a name is written. Zombie lets only first-order values cross from its programs into its logic ([Casinghino, Sjöberg and Weirich](https://www.seas.upenn.edu/~sweirich/papers/popl14-trellys.pdf)), and Liquid Haskell trusts a refinement only of a term that does not diverge ([Vazou and others](https://goto.ucsd.edu/~rjhala/papers/refinement_types_for_haskell.html)).

## Weighed against it

- **What a proof relies on, read at each call**: each definition publishing the parameters its erased positions rely on, and a call handing one what is not known total refused. It keeps every lemma, and has to know where each value handed to such a parameter came from, a `Box`, a channel, a host row or a dictionary among them, which no term at the call states.
- **Erasure keeping and running such a proof**: outside the trusted base, with a run-time form for proofs, paid for as the program runs.
- **A function type or a type marked total or inhabited**, as F*'s `Dv`, Dafny's three arrows and Lean's inhabited `partial def` mark them: Curios checks totality and does not annotate it.

## Open

- **What counts as computing a term applies a function**: read off each callee's published application summary, or any free variable whose type holds a function. A local bound by a `let` of retained code is a value, though the checkers unfold it.
- **What it refuses in `/std`**, its tests and the programs.
- **Whether a case split on a handed function's result, with every case standing, stays**: the routes found release a proposition only through a match with no arm, a projection, or a descent.

## Stages

1. **The prototype.** The rule in a scratch build, and every declaration of `/std`, its tests and the programs it refuses, listed. Check: each program above refused; *Open* answered and put to the user.
2. **The rule**, in the shared analysis both checkers read. Check: each program above refused by both checkers, as a proof releasing from a term it did not compute; a lemma restated to take a computed value, accepted; a control releasing from a value, accepted.

## Verification and retirement

Each program above is refused by both checkers. The totality decision states the rule, its paragraph on the three routes to `False` the route this closes, and the positivity decision's premise about a record sent to an `induct` is restated beside it.
