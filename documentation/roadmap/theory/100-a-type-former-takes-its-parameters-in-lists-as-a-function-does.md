# A type former takes its parameters in lists, as a function does

**Adopted, and not refined yet.** A type former declares its parameters in lists, as a function does, so a former short of its last list is a call: `struct Scoped(s: Scope)(A: Type): Type` is applied `Scoped(s)(A)`, and `Scoped(s)` is the monad of what runs in `s`. What it buys: a monad over a context is named by its former, where today it is named by a lambda, `(A: Type) => State(S, A)`, or by a second public name that only answers that lambda, as `Io/Scoped(s)` does for `Io/Within(s, A)`; and a report names such a monad as a signature does. The user adopted it on 2026-12-19.

**Its next step is refinement**: the questions under *Open*, each settled with what it moves read in a scratch build, and the stages drawn from them. It waits on no other specification.

## What is missing

Read at `c63d65473`, the answers below taken at 0.17.1.

[A call fills one parameter group](../../design/theory/a-call-fills-one-parameter-group.md) gives a function as many lists as its type opens, `let f(T: Type) -> (Nat) -> Type` called `f(T)(n)`, and a type former one list of parameters before its indices. `struct State(S: Type)(A: Type): Type` is refused, "a structure states its sort before its fields", and `State(Nat)` is refused for its count, "`State` takes 2 arguments".

So `/std` names a monad over a context by a lambda, in seventeen witness heads under `curios-prelude-build/std/`: `State.crs`'s `Monad((A: Type) => State(S, A))`, `Result.crs`'s, `Parse.crs`'s over `Of`, `Flt/Env.crs`'s `Monad/Lift`, four of `Try.crs`'s, four of `Io.crs`'s and five of `Test.crs`'s. No program under `programs/` writes one. A report prints the lambda: `State/pure(@Nat, 1)!` in a body answering `Try(Io, Str, Nat)` is refused for want of ``Monad/Lift((x0) => State(Nat, x0), (x1) => Try(Io, Str, x1))``, "needed to sequence a `(x0) => State(Nat, x0)` action in this `(x0) => Try(Io, Str, x0)` region".

A signature needs the same form. A function that runs in a scope and can fail answers a `Try` over the scope's monad, `Try(Io/Scoped(s), Io/Error, File(s))`, and `Io/Scoped` (`curios-prelude-build/std/Io.crs`) is a public name for that alone, `(A) => Within(s, A)`. Where an action of the scope has no lift into such a region, the report writes the one monad both ways, ``Monad/Lift((x0) => Within(s, x0), (x1) => Try(Scoped(s), Nat, x1))``.

## Settled

- **A former declares its lists, and nothing is curried that its author did not write so.** One declared in one list keeps it.
- **`Io/Scoped` is the type of an action run in a scope**, its scope in a list of its own, and `Io/Within` goes: `Io/Within(s, A)` becomes `Io/Scoped(s)(A)`, and a signature that names the monad, `Try(Io/Scoped(s), Io/Error, File(s))`, stays as it is written. `Io/Scope` stays the type of a scope itself, the value a body is handed and opens into.

## What is known

- **A definition names the monad today.** With `let Keeping(S: Type) -> (Type) -> Type => (A: Type) => Keep(S, A);` over a `struct Keep(S: Type, A: Type)`, `satisfy (@S: Type) -> Monad(Keeping(S))` is accepted, `!` sequences a `Keep(Nat, Nat)` by it, and a premise a program writes `Keeping(Str)` at is reported as ``Monad(Keeping(Str))``. A report names a region's monad as it was written where a signature applies a definition: with `let Flow(A: Type) -> Type => Try(Io, Str, A);` and a `Tally` of `State`, the same refusal reads ``Monad/Lift(Tally(Nat), Flow)``, "needed to sequence a `Tally(Nat)` action in this `Flow` region" (`written_monad`, `curios-elab/src/resolve.rs`). The lambda is printed where the signature applies the former itself, which is how the programs here write it.
- **An index stands in for the second list, a universe up.** `induct Ix(S: Type): (A: Type) -> pub Type | mk(@A: Type, a: A, …): (A) end` is applied `Ix(S)`, and `satisfy (@S: Type) -> Monad(Ix(S))` is accepted. Its constructor holds the type, so the family lives above what it is handed, and a structure has no index. That closes it to this use. `!` does not sequence at it: a function that answers `Ix(Nat)(Nat)` and runs two actions of it is refused, `universe inconsistency`, and where the answer is left to the `!`, the region is `not a monad`. And a type that holds an action answering itself, accepted over `struct Within(_: Tag, A: Type)`, is refused over the indexed form for its level.
- **What the lists move.** `Result`, `State` and `Try` are written applied in full 292 times in `curios-prelude-build/std/`, 34 in `programs/` and 6 in the documentation, each `Try(Io, Str, Nat)` becoming `Try(Io, Str)(Nat)` where the former declares two lists. Their witness heads are what it spares, so for those three the common use pays for the rare one. An action of a scope is the other way about: `/std` names its monad 87 times, 63 of them by `Io/Scoped` and 24 by the lambda, and writes the action in full 67 times.
- The decision turns down currying every parameter separately, "which makes `Pair(A)(B)` of a two-parameter struct for nothing the one split does not give", and does not weigh a former declaring its lists as a function does.
- A former short of its full application is already its η-form, the lambdas over its node one to a call ([A type former applied in full is its node](../../design/theory/a-type-former-applied-in-full-is-its-node.md), `curios_core::former_eta`), `(T) => (n) => Vec(T)(n)`. The printer spells a family at its parameters back as that call and writes the lambda for a former at some of them, which "is no call the grammar has" (`writable_former`, `curios-surface/src/from_core.rs`). With lists declared, a former short of its last list is a call its reader can write.
- Lean, Agda and Rocq apply by juxtaposition, so every former is curried and Lean's `StateT σ m` names the monad bare ([`StateT`](https://github.com/leanprover/lean4/blob/2ea574b6a2e765ffdb0d8a18946924ad203c66bf/src/Init/Control/State.lean#L94)); Haskell's type constructors are curried and its synonyms applied in full. Scala grew type lambdas, `[A] =>> Either[E, A]`, because a bracketed application has no partial form ([type lambdas](https://docs.scala-lang.org/scala3/reference/new-types/type-lambdas.html)).

## Open

- **Which other formers of `/std` take their last parameter in a list of its own**: `Test/Within`, which would then be `Test/Scoped`, `Of`, `Result`, `State` and `Try`. One that keeps its one list keeps its lambda, in a witness head and in a report, and the report can be mended alone: a region or an action whose monad is a lambda over a former's last parameter stated by the type it was read off, `Try(Io, Str, Nat)`, which its reader wrote. How a monad is named in a report is then this specification's alone: a report shows a term as its reader can write it, and a monad a missing embedding names as the name written ([A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md)), which a lambda over a former's last parameter is not.
- Where the lists are written: `struct State(S: Type)(A: Type): Type`, and beside an `induct`'s `(params): (indices) -> Sort`, whether a family takes several parameter lists and indices together.
- What Core holds: the former's node keeping one flat parameter list, its lists the η-form's layers, or the node recording them. The region reader takes the last parameter of a flat list for the answer's place (`monad_shape`, `curios-elab/src/elaborate/binding.rs`), so a flat list leaves it as it is.
- What a report prints, the η-form short of its last lists as the partial call; and what a witness key reads, `Monad(State(S))` against a head spelled either way.
- What else reads the lists: the region reader that sequences `!`, the printers and `wonder`'s rungs, the grammars under `editors/`.

## Retirement

Retired when a former declares its lists, `Io/Within` is gone, and each former that took its last parameter apart is named bare in its witness heads. It restates [A call fills one parameter group](../../design/theory/a-call-fills-one-parameter-group.md), which gives a former one list of parameters.
