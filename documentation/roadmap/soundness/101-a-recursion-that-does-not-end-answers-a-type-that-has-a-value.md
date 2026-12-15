# A recursion that does not end answers a type that has a value

A proof about what a function answers holds only if there is an answer to speak of. Erasure deletes a proof without running it, so where the function never returns, the program goes on and acts on what the proof claimed. Both checkers meet this where the proof is written: each reads how a proof came by what it claims and refuses it where that may be a function that does not return ([Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md)). The reading has to recognise every way a proof can take an answer apart, and a way it does not recognise is accepted. Some two dozen such ways are known today, listed under [The programs](#the-programs), each a well-typed program that reads a natural number as a string.

**What changed.** The rule below was adopted on 2026-12-15. It reopens the choice of 2026-12-03 that a type is asked to have a value where a proof relies on it, "so general recursion keeps every type it has": what that choice keeps is a loop at a type with no value, which nothing in `/std` or `programs/` writes, and what it costs is every route the reading does not recognise. Whether a type has a value is no longer read off it: the certifier builds a value and types it with its own judgment, so a slip in building refuses and admits nothing. The rule is stated of whatever may not return, a recursion being the one such term today, which [A decided fact is an equation, and a primitive asks no proof](../arithmetic/101-a-decided-fact-is-an-equation-and-a-primitive-asks-no-proof.md) rests on for an operation outside its domain. A hunt over the rule is a charter, filed when stage 1 lands, and the specification retires on its own checks.

## What is wrong today

Over `struct Never: Type { n: Nat, ok: Holds(n < 0) }`, a structure nothing can build, and `never(k) => never(k)` at `(Nat) -> Never`, both checkers accept a proof that obtains `False` from what `never` would answer, handed to the proof as a parameter:

- **Out of data.** `List/get(fs, 0, @at)(1).ok`, over `fs: List((Nat) -> Never)`: the function applied is an element of a list, and the reading follows a function only from a name.
- **Out of a part of an answer.** `match mine(xs, g) | [] => at | [h, ..] => h.ok end`, where `mine` builds `[g(h), ..]`: the list has a value whatever its elements do, so its parts are taken for values too. Six more spellings are accepted.
- **Through a lemma.** `apply(@V: Type, v: V, h: (V) -> False) -> False => h(v)` is filed as obtaining from neither argument, so `apply(f(1), (n) => n.ok)` is accepted where `f(1).ok` is refused.
- **Through a head the reading cannot place.** Sixteen programs found by one pass over the reading's defaults: `lemma(0)(f(0))` where `lemma(0, f(0))` is refused, `(match b | true => f | false => f end)(0).ok`, a law read out of a list, a lambda closing over an answer already read as none.

In each, `cast(…, 5)` at `Str` runs to exit 0 and prints nothing. No closed proof of `False` is known: a proof naming `never` itself is refused.

The same reading refuses proofs that are harmless. Under `f: (A) -> A` and `x: A`, `law(f(x))` is refused where `law(x)` is accepted, though `x` shows that `A` has a value for `f(x)` to stand for. So a theorem over `/std/ops`'s `Semiring`, `Ring`, `OrderedSemiring` or `OrderedRing` cites a law at a variable alone, `add_zero(x + y)` being refused, and nothing past the laws themselves is proved of every carrier.

## The design

**One rule, asked where a recursion is defined: it is shown to end, or it answers a type that has a value.** `never` is then refused at its definition, and no program holds the function these proofs need. The lemmas themselves stay accepted: each is true of every function that returns.

**Why it is enough.** No checker unfolds a recursion not shown to end, so whatever a proof concludes of one it concludes of any function of that type. Where the type has a value there is a function that returns: the one that answers as the recursion does where that returns, and that value elsewhere. The proof holds of it, and the program meets only answers the two share. This is an argument and not a proof over a model, as the decision says of the totality rules it stands among.

**A value is shown by building one.** The certifier builds a value of the member's type and types it with its own `check`, each candidate in a scope whose records it takes back. A number, a text, a truth value and a list each have a literal; a tuple or a structure is built from a value of each field, a field that is a proof decided at the values built for the others; a family from its first constructor whose payload is built, a hidden entry taken first from the family's indices, which are what a constructor's targets name; a function as a lambda, its parameters taken as given. What the scope gives is a value too: a local, a field or a component of one, and one applied to values built for its parameters, set aside while they are built. The one fact taken without a term is that a carrier of an effect has a value at every type, `Io`, a box, a latch and a handle, as [Effects are descriptions, and the carrier has no eliminator](../../design/theory/effects-are-descriptions-and-the-carrier-has-no-eliminator.md) states: each is a local assumed for the span of the search, at a function over the parameters opened around it. A type variable has none unless the scope gives one; a type that stands unreduced has none, an operation answering a type among them, `List/fold(xs, Empty, (_, t) => t)` being no carrier; a family met again inside itself has none, data that never ends being none.

**A member of a group being checked gives nothing.** An inner recursion answering one in its place may call back the group around it, whose descent was shown with that recursion folded, and the group no longer descends once the recursion is read as the value it answers.

**Who asks it.** The certifier alone, as [A check that only refuses is the certifier's alone](102-a-check-that-only-refuses-is-the-certifiers-alone.md) holds. The program is told so as of its own fault, in words built outside the trusted base from what the refusal names, at the member's declaration, or the enclosing one for a recursion written in a term:

```text
no value
│  `iterate` is not shown to end, and no value of what it answers, `R`, was found
│  a recursion not shown to end answers a type that has a value, so what a proof concludes of it holds of a function that returns
│  a parameter at `R` would give it one
```

A recursion written in a term is named as one in the declaration that holds it, "a recursion in `f`", and the last line stands only where what it answers, as written, is a type the member's own parameters bind. It is the first refusal the program is told of as its own that only the certifier makes, and [A check that only refuses is the certifier's alone](102-a-check-that-only-refuses-is-the-certifiers-alone.md) tells each rule it moves the same way.

**What leaves.** The reading of proofs, `curios-analysis/src/obtain.rs`, 1,081 lines with their comments; what each definition publishes for it, `Obtains`; what each checker's typing notes of every local a proof applies, `LocalHead`; and `known_inhabited`, which the built value replaces. That a proof reaches no recursion not shown to end stays as it is.

## What it costs

- **A generic loop.** `iterate(@R: Type, step: (S) -> Step(S, R), s: S) -> R` is refused, since `R` may be empty. It is written with a value of `R` to fall back on, or answering `Option(R)`, or in `Io`.
- **A structure whose only values a default does not reach.** `Positive { n: Nat, ok: Holds(0 < n) }` has a value and the search does not find it, trying zero alone. It is written answering an `Option`.
- **A value only a proof holds.** Under `@h: Has(A)`, `Has` a proposition whose constructor holds an `A` no index names, a loop at `A` is refused: no term takes data out of a proposition. It is written with the value as a parameter. `/std` has no such proposition, and building a proof that the type has a value, which may take a given proof apart, is a finding of its own.
- **Data that never ends.** `induct Stream | more(head: Nat, rest: () -> Stream)` has no value that ends, so `from(n) => Stream/more(n, () => from(n + 1))` is refused, as is a server answering its next state from each request. Nothing in `/std` or the programs asks for it, and a case is easier to add than to remove.
- **Nothing in the library or the programs.** Read at `c4cccdca8` in this specification's worktree, the rule in the certifier and the reading of proofs turned off in both checkers: `/std` checks, and so does each of the 32 programs under `programs/`. The soundness board admits none of its 22 tickets.
- **Tests.** Of the 2,347 tests of the four crates that hold the checkers and `curios`'s rules, the rule moves 48 and the reading's leaving 30 more. Each program still refused is refused at its loop, and each admitted holds none, its lemma true of every function that returns.

## What was tried instead

**Repairing the reading.** A prototype gave it three grades, a value, a value some of whose parts may be none, and no value, and published a grade for each parameter of each definition. Each of its eight versions refused the forging programs known by then, and the next round turned up another spelling. A step added to keep two harmless proofs let a forgery through and was taken out. The last version did not build `/std`, two true lemmas of `Map` being refused. It makes the most intricate reading of the trusted base larger, and it is complete only if every spelling has been thought of.

**Reading whether a type has a value.** A prototype read it off the type's formers, trusted as `known_inhabited` is, took an operation that answers a type for a carrier, and accepted a recursion answering `List/fold(xs, Empty, (_, t) => t)`: a misreading there is a hole, as one in the reading of proofs is. A value built and typed refuses where it is wrong.

**A value written beside the group by the elaborator**, as Lean's `opaque` holds one. It changes the stored group, its text and every fixture holding one, and `Io(A)` still needs the stated fact, since `/std/Proc/halted`, which answers it, is itself a loop.

## Peers

Lean asks the same at the definition: a `partial def` compiles only where its type is shown inhabited by an instance, a term the kernel types, and is an opaque constant afterwards ([reference](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/)). PVS asks that a type have a value before a constant of it is declared, the existence condition of its type checker ([PVS language reference](https://pvs.csl.sri.com/doc/pvs-language-reference.pdf)). Zombie keeps the two halves of the language apart by a mark on each judgment, and refuses a proof the application of a function that may not return ([Casinghino, Sjöberg and Weirich](https://www.seas.upenn.edu/~sweirich/papers/popl14-trellys.pdf)), which is where Curios stands today. [Pédrot and Tabareau](https://dl.acm.org/doi/10.1145/3371126) show why the two cannot simply be mixed: an effect a proof can observe, substitution and dependent elimination together are inconsistent, non-termination their first example.

## Stages

### Stage 1: the rule

The certifier refuses a recursion not shown to end of whose type it builds no value, and the program is told so as above. [Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md) states the rule, a charter for a hunt over it is filed, and so is the finding of a value only a proof holds.

**Check.** [The programs](#the-programs) are refused at the loop they hold, and their controls as they are today; the costs above as tests, each beside the spelling that is accepted; a fold over types left unreduced has no value; an inner recursion answering a call of the group around it is refused; the report's words and place; `/std` and each program of `programs/` check.

### Stage 2: the reading of proofs leaves

`obtain.rs`, `Obtains`, `LocalHead` and `known_inhabited` are deleted from both checkers and from a stored unit, and [Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md), [`curios-cert`'s README](../../../curios-cert/README.md), [`curios-analysis`'s README](../../../curios-analysis/README.md) and `documentation/language.md` are restated. The charters on the reading go.

**Check.** The board's report unchanged but for the rule a ticket is refused by; the harmless proofs above accepted, as tests: `law(f(x))`, and `add_zero(x + y)` of a concept at `Prop` over a handed `Add`; the suites on totality, each test that moves read by itself and named in the commit; a stored unit differs by what a definition no longer files, and the verdicts and the modules emitted for `/std` and `programs/` do not.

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

Both stages' checks hold. The specification is then deleted, and the charter filed at stage 1 holds the hunt over the rule.
