# A type former takes its parameters in lists, as a function does

**Not refined yet.** A monad over a context, `State(S)` or `Try(M, E)`, has no name but a lambda, because a type former takes one list of parameters: a wart on the path every effectful program takes, written at each witness head that names such a monad and read in every report the region reader makes of one. What follows is what the tree shows and the questions a design answers.

**Its next step is a bounded investigation**: a design of a former's further parameter lists, put to the user as a theory decision with its stages, or the reason the one list stays. It waits on no other specification.

## What is missing

[A call fills one parameter group](../../design/theory/a-call-fills-one-parameter-group.md) gives a function as many lists as its type opens, `let f(T: Type) -> (Nat) -> Type` called `f(T)(n)`, and a type former one list of parameters before its indices. `struct State(S: Type)(A: Type): Type` is refused, "a structure states its sort before its fields", and `State(Nat)` is refused for its count, "`State` takes 2 arguments". An index cannot stand in for the second list: an index of sort `Type` puts its family a universe up.

So `/std` names a monad over a context by a lambda, in nine witness heads under `curios-prelude-build/std/`: `State.crs`'s `Monad((A: Type) => State(S, A))`, `Result.crs`'s, four of `Try.crs`'s, `Parse.crs`'s over `Of`, and the `Monad/Lift` heads of `Test.crs` and `Flt/Env.crs`. A report prints the lambda: at `b101bff6a`, `State/pure(1)!` in a body answering `Try(Io, Str, Nat)` is refused for want of ``Monad/Lift((x0) => State(?, x0), (x1) => Try(Io, Str, x1))``, "needed to sequence a `(x0) => State(?, x0)` action in this `(x0) => Try(Io, Str, x0)` region".

## What is known

- The decision turns down currying every parameter separately, "which makes `Pair(A)(B)` of a two-parameter struct for nothing the one split does not give", and does not weigh a former declaring its lists as a function does.
- A former short of its full application is already its η-form, the lambdas over its node one to a call ([A type former applied in full is its node](../../design/theory/a-type-former-applied-in-full-is-its-node.md), `curios_core::former_eta`), `(T) => (n) => Vec(T)(n)`. With lists declared, the η-form short of its last list is what a written partial call `State(S)` reads as, and a printer can spell it back as that call, which its reader can write.
- Lean, Agda and Rocq apply by juxtaposition, so every former is curried and Lean's `StateT σ m` names the monad bare; Haskell's type constructors are curried and its synonyms applied in full. Scala grew type lambdas, `[A] =>> Either[E, A]`, because a bracketed application has no partial form.

## Open

- Where the lists are written: `struct State(S: Type)(A: Type): Type`, and beside an `induct`'s `(params): (indices) -> Sort`, whether a family takes several parameter lists and indices together.
- What Core holds: the former's node keeping one flat parameter list, its lists the η-form's layers, or the node recording them.
- What a report prints, the η-form short of its last lists as the partial call; and what a witness key reads, `Monad(State(S))` against a head spelled either way.
- What else reads the lists: the region reader that sequences `!`, the printers and `wonder`'s rungs, the grammars under `editors/`.

## Retirement

Retired when a former declares its lists and the nine heads name their monads bare, or when the user decides the one list stays, recorded in the decision's **Rejected** paragraph.
