# A monad is read off a type in one place, and two are told apart by conversion

**A bug.** A report spells one monad two ways, and one of them no reader can write. The first half of the title holds: `!`, a lift and every call generic over a type function read which argument of a family is the value off the witness their goal awaits, and the monads of a `!` are told apart by conversion.

**Its next step is a delivery**, stage 3.

## What is wrong today

Each is checked on standard input by `check -` with the compiler built from `aefc5f97e`.

- **A report spells one monad two ways, one of them no reader can write.** Over `struct Fwd(S: Type, A: Type)`, a monad in its last parameter, a missing edge reads "needed to sequence a `(x0) => Fwd(Bool, x0)` action", a function over a binder the compiler minted where the program wrote `(A: Type) => Fwd(S, A)`; and the tests of `curios/src/tests/effects/lift.rs` hold `Parse(Str)` for the monad of `Parse(I: Type, use Input(I), A: Type)`, a former applied one argument short, which written in a program is refused, "argument count mismatch", "`Parse` takes 2 arguments", where `(A: Type) => Parse(Str, A)` is accepted.

## What is known

- **One reader takes a family's last parameter for the value without asking**: `written_monad` (`curios-elab/src/resolve.rs`), the last explicit argument, for the report of a missing edge. Every other asks the witness (`function_stated`, `curios-elab/src/resolve/stated.rs`).

## How peers answer it

Lean 4 lifts by a coercion reached only where the action's type has failed to unify with the expected one: it splits both types at their last argument, asks definitional equality of the two monads whole, and synthesizes `MonadLiftT` where they differ; a lift it cannot make is told as the generic mismatch, and nothing advises one. Haskell, PureScript and Idris 2 insert nothing, `lift` and `liftIO` being written; Koka's effects are rows, widened by unification. Every peer that infers a type function is right-biased: Lean's last argument, Idris 2's rightmost arguments, and Haskell's and PureScript's kinds, whose synonyms cannot be partially applied, so a family whose value comes first takes a newtype. None reads the value's place off an instance; what does is a unification hint, declared apart from what it serves: Matita's [Hints in Unification](https://doi.org/10.1007/978-3-642-03359-9_8), Coq's canonical structures and Lean 4's `unif_hint`.

## The design

3. **A monad is spelled as a reader can write it.** A bare former is spelled bare; any other as the function its witness states, under the names the family gives its parameters, `(A) => Fwd(Bool, A)`.

**Rejected.** Refusing a witness whose function is not its former's last arguments, in order, where it is declared: every peer's answer where a peer answers at all, Haskell's and PureScript's kinds making it structural, and Lean accepting the instance and never finding it. It enforces the convention where the witness states the fact, so the guess stays an answer made up beside a program that says otherwise, and it refuses a program that runs: with `let M(A: Type) -> Type => Back(A, Nat);`, `Monad/bind(@M, one(), (n) => Monad/pure(@M, n + 1))` is accepted over a witness at `(A: Type) => Back(A, Nat)` and answers `2`. The function a witness is declared at is any function over types, and only the inference guesses (decided by the user on 2026-12-22). Should the imitation's prototype not hold, the design is asked again. **Rejected.** Reading the monad off the witness at a `!` alone, which leaves `Monad/pure`, a lift and every generic call on the guess.

## What it does not take

- **An action that names no monad** is one of its region's monad at a `!`, and of the monad it is embedded into in an embedding written out, as [the decision on `Try` and lifting](../../design/prelude/a-fallible-operation-returns-try-and-bang-lifts-along-declared-edges.md) states, and no stage changes that: an action whose monad is still a hole is not apart from its region's.
- **A lift anywhere but at a `!`**, a region's tail among them, stays written out, as the decision states.
- **What a lint takes for an action.** `classify` (`curios-elab/src/context/sites.rs`) takes a type for an action of its region where one former heads both and a `Monad` witness is declared at it; it guesses no value slot and inserts nothing, and what it asks stays.

## Stages

3. **A monad is spelled as a reader can write it.** Check: a missing edge from `Fwd(Bool, _)` reads `(A) => Fwd(Bool, A)` and one from `Back(_, Bool)` reads `(A) => Back(A, Bool)`, and the three reports of `curios/src/tests/effects/lift.rs` that hold `Parse(Str)`, `Parse(/std/Bytes)` and `Parse(T)` read the function, each pasted back accepted.
4. **The decision states it.** The sentence of [the decision on `Try` and lifting](../../design/prelude/a-fallible-operation-returns-try-and-bang-lifts-along-declared-edges.md) that the witness says which parameter is the value stands, now of every concept over a type function.

## Verification and retirement

Verified by the programs above. Retired with the decision owning the rule.
