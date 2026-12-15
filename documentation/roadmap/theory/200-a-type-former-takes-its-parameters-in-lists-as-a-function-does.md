# A type former takes its parameters in lists, as a function does

**Not refined yet.** A type former takes one list of parameters, so a former short of its last one, `State` at its state alone, has no call that says it. A monad over a context is named by a lambda, `(A: Type) => State(S, A)`, or by a definition that answers that lambda, and a report prints the lambda where a signature applies the former itself. Nothing is refused for it: what it costs is nine witness heads of `/std`, and the reading of a report that names such a monad.

**Its next step is a bounded investigation**: whether the lists are worth what they move, put to the user as a theory decision with its stages, or the reason the one list stays. It waits on no other specification.

## What is missing

Read at `c63d65473`, the answers below taken at 0.17.1.

[A call fills one parameter group](../../design/theory/a-call-fills-one-parameter-group.md) gives a function as many lists as its type opens, `let f(T: Type) -> (Nat) -> Type` called `f(T)(n)`, and a type former one list of parameters before its indices. `struct State(S: Type)(A: Type): Type` is refused, "a structure states its sort before its fields", and `State(Nat)` is refused for its count, "`State` takes 2 arguments".

So `/std` names a monad over a context by a lambda, in nine witness heads under `curios-prelude-build/std/`: `State.crs`'s `Monad((A: Type) => State(S, A))`, `Result.crs`'s, four of `Try.crs`'s, `Parse.crs`'s over `Of`, and the `Monad/Lift` heads of `Test.crs` and `Flt/Env.crs`. No program under `programs/` writes one. A report prints the lambda: `State/pure(@Nat, 1)!` in a body answering `Try(Io, Str, Nat)` is refused for want of ``Monad/Lift((x0) => State(Nat, x0), (x1) => Try(Io, Str, x1))``, "needed to sequence a `(x0) => State(Nat, x0)` action in this `(x0) => Try(Io, Str, x0)` region".

## What is known

- **A definition names the monad today.** With `let Keeping(S: Type) -> (Type) -> Type => (A: Type) => Keep(S, A);` over a `struct Keep(S: Type, A: Type)`, `satisfy (@S: Type) -> Monad(Keeping(S))` is accepted, `!` sequences a `Keep(Nat, Nat)` by it, and a premise a program writes `Keeping(Str)` at is reported as ``Monad(Keeping(Str))``. A report names a region's monad as it was written where a signature applies a definition: with `let Flow(A: Type) -> Type => Try(Io, Str, A);` and a `Tally` of `State`, the same refusal reads ``Monad/Lift(Tally(Nat), Flow)``, "needed to sequence a `Tally(Nat)` action in this `Flow` region" (`written_monad`, `curios-elab/src/resolve.rs`). The lambda is printed where the signature applies the former itself, which is how the programs here write it.
- **An index stands in for the second list, a universe up.** `induct Ix(S: Type): (A: Type) -> pub Type | mk(@A: Type, a: A, …): (A) end` is applied `Ix(S)`, and `satisfy (@S: Type) -> Monad(Ix(S))` is accepted. Its constructor holds the type, so the family lives above what it is handed, and a structure has no index.
- **What the lists move.** `Result`, `State` and `Try` are written applied in full 292 times in `curios-prelude-build/std/`, 34 in `programs/` and 6 in the documentation, each `Try(Io, Str, Nat)` becoming `Try(Io, Str)(Nat)` where the former declares two lists. The nine heads are what it spares, so the common use pays for the rare one.
- The decision turns down currying every parameter separately, "which makes `Pair(A)(B)` of a two-parameter struct for nothing the one split does not give", and does not weigh a former declaring its lists as a function does.
- A former short of its full application is already its η-form, the lambdas over its node one to a call ([A type former applied in full is its node](../../design/theory/a-type-former-applied-in-full-is-its-node.md), `curios_core::former_eta`), `(T) => (n) => Vec(T)(n)`. The printer spells a family at its parameters back as that call and writes the lambda for a former at some of them, which "is no call the grammar has" (`writable_former`, `curios-surface/src/from_core.rs`). With lists declared, a former short of its last list is a call its reader can write.
- Lean, Agda and Rocq apply by juxtaposition, so every former is curried and Lean's `StateT σ m` names the monad bare ([`StateT`](https://github.com/leanprover/lean4/blob/2ea574b6a2e765ffdb0d8a18946924ad203c66bf/src/Init/Control/State.lean#L94)); Haskell's type constructors are curried and its synonyms applied in full. Scala grew type lambdas, `[A] =>> Either[E, A]`, because a bracketed application has no partial form ([type lambdas](https://docs.scala-lang.org/scala3/reference/new-types/type-lambdas.html)).

## Open

- **Whether the lists are taken at all.** Against them: the one list stays, and the report alone is mended, a region or an action whose monad is a lambda over a former's last parameter stated by the type it was read off, `Try(Io, Str, Nat)`, which its reader wrote. That is the report's half of the wart, with nothing of the language moved, and it leaves the nine heads as they are. How a monad is named in a report is then this specification's alone: a report shows a term as its reader can write it, and a monad a missing embedding names as the name written ([A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md)), which a lambda over a former's last parameter is not.
- Where the lists are written: `struct State(S: Type)(A: Type): Type`, and beside an `induct`'s `(params): (indices) -> Sort`, whether a family takes several parameter lists and indices together.
- What Core holds: the former's node keeping one flat parameter list, its lists the η-form's layers, or the node recording them.
- What a report prints, the η-form short of its last lists as the partial call; and what a witness key reads, `Monad(State(S))` against a head spelled either way.
- What else reads the lists: the region reader that sequences `!`, the printers and `wonder`'s rungs, the grammars under `editors/`.

## Retirement

Retired when a former declares its lists and the nine heads name their monads bare, or when the user decides the one list stays, recorded in the decision's **Rejected** paragraph.
