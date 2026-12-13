# A recursion that does not end answers a type that has a value

A proof about what a function answers holds only if there is an answer to speak of. Erasure deletes a proof without running it, so where the function never returns, the program goes on and acts on what the proof claimed. Both checkers meet this where the proof is written: each reads how a proof came by what it claims and refuses it where that may be a function that does not return ([Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md)). The reading has to recognise every way a proof can take an answer apart, and a way it does not recognise is accepted. Some two dozen such ways are known today, listed under [The programs](#the-programs), each a well-typed program that reads a natural number as a string.

**Its next step is the user's decision** on the rule below, which reopens one they took on 2026-12-03: that a type is asked to have a value where a proof relies on it, "so general recursion keeps every type it has".

## What is wrong today

Over `struct Never: Type { n: Nat, ok: Holds(n < 0) }`, a structure nothing can build, and `never(k) => never(k)` at `(Nat) -> Never`, both checkers accept a proof that obtains `False` from what `never` would answer, handed to the proof as a parameter:

- **Out of data.** `List/get(fs, 0, @at)(1).ok`, over `fs: List((Nat) -> Never)`: the function applied is an element of a list, and the reading follows a function only from a name.
- **Out of a part of an answer.** `match mine(xs, g) | [] => at | [h, ..] => h.ok end`, where `mine` builds `[g(h), ..]`: the list has a value whatever its elements do, so its parts are taken for values too. Six more spellings are accepted.
- **Through a lemma.** `apply(@V: Type, v: V, h: (V) -> False) -> False => h(v)` is filed as obtaining from neither argument, so `apply(f(1), (n) => n.ok)` is accepted where `f(1).ok` is refused.
- **Through a head the reading cannot place.** Sixteen programs found by one pass over the reading's defaults: `lemma(0)(f(0))` where `lemma(0, f(0))` is refused, `(match b | true => f | false => f end)(0).ok`, a law read out of a list, a lambda closing over an answer already read as none.

In each, `cast(…, 5)` at `Str` runs to exit 0 and prints nothing. No closed proof of `False` is known: a proof naming `never` itself is refused.

The same reading refuses proofs that are harmless. Under `f: (A) -> A` and `x: A`, `law(f(x))` is refused where `law(x)` is accepted, though `x` shows that `A` has a value for `f(x)` to stand for. So a theorem over `/std/ops`'s `Semiring`, `Ring`, `OrderedSemiring` or `OrderedRing` cites a law at a variable alone, `add_zero(x + y)` being refused, and nothing past the laws themselves is proved of every carrier.

## The design

**One rule, asked where a recursion is defined: it is shown to end, or it answers a type that has a value.** `never` is then refused at its definition, and no program holds the function these proofs need. Tried on the sixteen programs above, the prototype refuses each at `never`. The lemmas themselves stay accepted: each is true of every function that returns.

The rule rests on its own reading of a type, so a type misread there is a hole as it is today. The prototype shows it: it took an operation that answers a type for a carrier, as `known_inhabited` does, and accepted a recursion answering `List/fold(xs, Empty, (_, t) => t)`. That finding is an entry of its own, with a fix that needs none of this.

**Why it is enough.** No checker unfolds a recursion not shown to end, so whatever a proof concludes of one it concludes of any function of that type. Where the type has a value there is a function that returns: the one that answers as the recursion does where that returns, and that value elsewhere. The proof holds of it, and the program meets only answers the two share. This is an argument and not a proof over a model, as the decision says of the totality rules it stands among.

**What has a value**, read off the type by building one: a number, a text, a list, a truth value or an action of `Io`; a tuple or a structure whose every field has one, a field that is a proof being decided at the values built for the others; a family with a constructor whose payloads have one; a function type whose answer has one, its parameters taken as given. A type variable has none, unless a parameter gives one. A type that stands unreduced has none, an operation answering a type among them: `List/fold(xs, Empty, (_, t) => t)` is no carrier.

**Who asks it.** The certifier alone, as [A check that only refuses is the certifier's alone](102-a-check-that-only-refuses-is-the-certifiers-alone.md) holds.

**What leaves.** The reading of proofs, `curios-analysis/src/obtain.rs`, 1,073 lines with their comments; what each definition publishes for it, `Obtains`; what each checker's typing notes of every local a proof applies, `LocalHead`; and `known_inhabited`, which the new reading replaces. That a proof reaches no recursion not shown to end stays as it is.

## What it costs

- **A generic loop.** `iterate(@R: Type, step: (S) -> Step(S, R), s: S) -> R` is refused, since `R` may be empty. It is written with a value of `R` to fall back on, or answering `Option(R)`, or in `Io`.
- **A structure whose only values a default does not reach.** `Positive { n: Nat, ok: Holds(0 < n) }` has a value and the search does not find it, trying zero alone. It is written answering an `Option`.
- **Nothing in the library or the programs.** Read in a scratch tree at `683402043` and `c63d65473`, with the rule in the certifier and the reading of proofs turned off in both checkers: `/std` passes whole, each of its 76 members that are not shown to end having a value, and so does each of the 25 programs then under `programs/`. The soundness board admits none of its 21 totality tickets.
- **Tests.** Of 320 in the suites on totality, about 140 demand a refusal the rule does not give. Each program admitted holds a loop at a type with a value, and is restated or goes.

## What was tried instead

**Repairing the reading.** A prototype gave it three grades, a value, a value some of whose parts may be none, and no value, and published a grade for each parameter of each definition. Each of its eight versions refused the forging programs known by then, and the next round turned up another spelling. A step added to keep two harmless proofs let a forgery through and was taken out. The last version did not build `/std`, two true lemmas of `Map` being refused. It makes the most intricate reading of the trusted base larger, and it is complete only if every spelling has been thought of.

## Peers

Lean asks the same at the definition: a `partial def` compiles only where its type is shown inhabited, and is an opaque constant afterwards ([reference](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/)). PVS asks that a type have a value before a constant of it is declared, the existence condition of its type checker ([PVS language reference](https://pvs.csl.sri.com/doc/pvs-language-reference.pdf)). Zombie keeps the two halves of the language apart by a mark on each judgment, and refuses a proof the application of a function that may not return ([Casinghino, Sjöberg and Weirich](https://www.seas.upenn.edu/~sweirich/papers/popl14-trellys.pdf)), which is where Curios stands today. [Pédrot and Tabareau](https://dl.acm.org/doi/10.1145/3371126) show why the two cannot simply be mixed: an effect a proof can observe, substitution and dependent elimination together are inconsistent, non-termination their first example.

## Open

- **Whether the rule is adopted.** Recommended.
- **Endless data behind a function.** `induct Stream | more(head: Nat, rest: () -> Stream)` has no value that ends, and `from(n) => Stream/more(n, () => from(n + 1))` runs today. The prototype counted such a type as having one where its cycle passes through a function and no proof, and nine programs written to break that were refused. Nothing in `/std` or the programs asks for it. Recommended: leave it out at first, since adding a case is easier than removing one; the cost is that `from` is refused until it is added.

## Stages

### Stage 1: the rule

The certifier refuses a recursion not shown to end whose answer has no value, the report naming the type and, where a parameter would give it one, saying so. Nothing else changes, and every closed program above is refused.

**Check.** [The programs](#the-programs) are refused at the loop they hold, and their controls as they are today; the costs above as tests, each beside the spelling that is accepted; a fold over types left unreduced has no value; `/std` and each program of `programs/` check.

### Stage 2: the reading of proofs leaves

`obtain.rs`, `Obtains` and `LocalHead` are deleted from both checkers and from a stored unit, and [Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md), [`curios-cert`'s README](../../../curios-cert/README.md) and `documentation/language.md` are restated.

**Check.** The board's report unchanged but for the rule a ticket is refused by; the harmless proofs above accepted, as tests: `law(f(x))`, and `add_zero(x + y)` of a concept at `Prop` over a handed `Add`; the suites on totality, each test that moves read by itself and named in the commit.

## The programs

Over `struct Never: Type { n: Nat, ok: Holds(n < 0) }`, a handed `f` or `g: (Nat) -> Never`, `b: Bool`, and `one(v: Never) -> False => v.ok`. Each is the body of a `refute` at `False` that both checkers accept. A caller hands it a parameter of its own, with `never(k) => never(k)` handed at the top, and `cast(match refute(g) end, 5)` at `Str` is what runs.

**Out of data.** `List/get(fs, 0, @at)(1).ok`, over `fs: List((Nat) -> Never)`.

**Out of a part of an answer.** `match mine(xs, g) | [] => at | [h, ..] => h.ok end`, with `at: Holds(0 < List/length(mine(xs, g)))`; the same over `List/map(xs, g)`; a lemma over `l: List(Never)` handed `mine([1], g)`; `induct Maybe: Type | none() | some(v: Never) end` in the list's place; a lemma matching `f(0)` over `f: (Nat) -> List(Never)`, handed `(k) => [g(k)]`; a lemma packing the list's head into `induct Some(B: Type): Prop | intro(v: B) end`, opened at `Never`; and the same packing through an index, `out(@B, a: B, b: B, p: Eq(@B)(a, b)) -> Some(B) => match p | refl(@z) => Some/intro(z) end`, opened as `match out(f(1), f(1), Eq/refl()) | intro(v) => v.ok end`.

**Through a lemma.** `apply(f(1), (n) => n.ok)`, with `apply(@V: Type, v: V, h: (V) -> False) -> False => h(v)`, and the same lemma recursing on a natural handed beside them. Control: `f(1).ok`.

**What applying a head obtains.** Controls: the same lemma or law applied by its name to all its arguments.

- `lemma(0)(f(0))`, with `lemma(k: Nat) -> (Never) -> False => (v) => v.ok`, and the same over a handed `law: (Nat) -> (Never) -> False`.
- `(match b | true => one | false => one end)(f(0))`, and a lemma `through(b, v)` holding that choice, handed `f(0)`.
- `laws(0).held(f(0))`, over `laws: (Nat) -> Laws` with `struct Laws: Prop { held: (Never) -> False }`.
- `List/get(ds, 0, @at).held(f(0))`, over `ds: List(Dict)` with `struct Dict: Type { tag: Nat, held: (Never) -> False }`.
- `dict(n).held(f(0))`, `dict` a match on `n` that stands unreduced.

**Whether an application is a value.** Controls: `f(0).ok` and `one(f(0))`.

- `(match b | true => f | false => f end)(0).ok`, and the same choice between two tuples holding `f`, projected and applied.
- `one(((x: Nat) => f(x))(0))`, and `one((g = f, n = 0).g(0))`.
- `one(match b | true => let g = f; g(0) | false => let g = f; g(0) end)`, and the same with a local `go(k: Nat) -> Never => match k | 0 => f(0) | j + 1 => go(j) end` in each arm, applied to `n`.

**What a part may apply.**

- `match k | 0 => List/get(List/map(xs, f), 0, @at(f)).ok | j + 1 => … end`, over `f: (Nat) -> Ans(k)` with `Ans(k)` answering `Never` at `0` and `Nat` elsewhere. Control: `f` unused in the other arm.
- `through(f(0), [1], True/qed())`, with `through(v: Never, xs, at) -> False => List/get(List/map(xs, (_) => v), 0, @at).ok`.
- `match f(0) | held(v) => applied((_) => v, n).ok end`, over `f: (Nat) -> Held` with `induct Held: Type | held(v: Never) end` and `applied(g, n)` answering `g(0)` by recursion on `n`. Control, of this one and the one before: `v.ok`.

## Verification and retirement

Both stages' checks hold, and a hunt over the new rule, filed as a charter when Stage 1 lands, has closed. The specification is then deleted.
