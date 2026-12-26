# A monad is read off a type in one place, and two are told apart by conversion

**A bug.** `!` reads the monad of an action and of its region by guessing that a family's last parameter is the value, at four places that each guess alone. So a `Monad` declared with its value first is accepted and every use of it refused, where [the decision](../../design/prelude/a-fallible-operation-returns-try-and-bang-lifts-along-declared-edges.md) has its witness say which parameter is the value. Half of the title holds already: a `!` asks conversion whether two monads differ.

**Its next step is an investigation**: stage 1's prototype, which answers what a pair does where it is met before the goal that would state its function. It ends with each program refused at `Back` accepted and no object of `/std` moved, or with the design asked again.

## What is wrong today

Each is checked on standard input by `check -` with the compiler built from `aefc5f97e`.

- **A `Monad` whose value comes first is accepted, and every use of it refused.** Over `struct Back(A: Type, S: Type)` and `satisfy (@S: Type) -> Monad((A: Type) => Back(A, S))`, which is accepted, `let n = tick()!; bpure(n)` in a body answering `Back(Nat, Bool)` is refused, "not a monad", "a function whose result is not a monad has nowhere to sequence one". Control: the same written value last, over `Fwd(S: Type, A: Type)`, is accepted. And an action of it under a `!` in an `Io` region is told "wanted: `Monad/Lift((x0) => Back(Nat, x0), Io)`", a monad the program never declared, its value fixed and its state abstracted.
- **A report spells one monad two ways, one of them no reader can write.** The value-last control above reads "needed to sequence a `(x0) => Fwd(Bool, x0)` action", a function over a binder the compiler minted where the program wrote `(A: Type) => Fwd(S, A)`; and the tests of `curios/src/tests/effects/lift.rs` hold `Parse(Str)` for the monad of `Parse(I: Type, use Input(I), A: Type)`, a former applied one argument short, which written in a program is refused, "argument count mismatch", "`Parse` takes 2 arguments", where `(A: Type) => Parse(Str, A)` is accepted.

## What is known

- **Four readers take a family's last parameter for the value, each by itself.** `imitate_flex_apply` (`curios-elab/src/convert.rs`), which solves a hole standing for a type function by abstracting the former's last arguments, for every implicit of that kind and not for `!` alone; `region_monad`, by that imitation; `monad_of` (`curios-elab/src/elaborate/binding.rs`), which a `!`, `region_monad` where the imitation declines and the report of a mismatch share; and `written_monad` (`curios-elab/src/resolve.rs`), the last explicit argument, for the report of a missing edge. No crate but `curios-elab` reads a value slot.
- **Nothing ties a witness to that guess.** A witness at a type function is keyed by the former at the head of its body whichever binder it abstracts (`HeadKey::of_whnf`, `curios-core/src/witness.rs`), so `Monad((A) => Back(A, S))` registers, and `?M(Nat) ≡ Back(Nat, Bool)` is then solved the other way.
- **Every `Monad` witness of `/std` is at a bare former or abstracts its former's last argument**: `Io`, `List`, `Option` and `Test` bare, and `State`, `Result`, `Try` and a parser's `Of` at their last parameter. The tests declare a dozen more concepts over a type function, and every witness of them a search for the form finds is value last too, one through a definition that reduces to its former.
- **A `!` alone reading the witness does not reach the cause.** A prototype over `f5a315b8f` in which `!` took its region's monad off the witness accepted `Back` and `Monad((A) => Both(A, A))`, and left refused, where the same programs written value last are accepted, `Monad/pure(1)` and a call of `first(@M: (Type) -> Type, use Monad(M), m: M(Nat))` at `Back(Nat, Bool)`, "never solved: the implicit argument `M`", and a `!` whose action is a `Back(Nat, Nat)`, "ambiguous argument", where `Fwd`'s reads "no witness" of the `Monad/Lift` it needs. The guess is conversion's, and every call generic over a type function meets it.

## How peers answer it

Lean 4 lifts by a coercion reached only where the action's type has failed to unify with the expected one: it splits both types at their last argument, asks definitional equality of the two monads whole, and synthesizes `MonadLiftT` where they differ; a lift it cannot make is told as the generic mismatch, and nothing advises one. Haskell, PureScript and Idris 2 insert nothing, `lift` and `liftIO` being written; Koka's effects are rows, widened by unification. Every peer that infers a type function is right-biased: Lean's last argument, Idris 2's rightmost arguments, and Haskell's and PureScript's kinds, whose synonyms cannot be partially applied, so a family whose value comes first takes a newtype. None reads the value's place off an instance; what does is a unification hint, declared apart from what it serves: Matita's [Hints in Unification](https://doi.org/10.1007/978-3-642-03359-9_8), Coq's canonical structures and Lean 4's `unif_hint`.

## The design

1. **One reader of a type's monad.** One function answers the monad of a type and the value it is applied to, by the imitation the second part states, and `region_monad`, `monad_of`'s callers and `written_monad` ask it, so no reader guesses a value's place by itself.
2. **A hole standing for a type function is imitated as the witness it awaits states it.** Where `C(?M)` waits and a witness of `C` is declared at the rigid side's former, `?M` is imitated as that witness states its function, its binders solved against the rigid side, so the hint is the witness the program already writes. The guess of the last arguments stays only where nothing states the function, a `@F: (Type) -> Type` under no concept, and two awaited goals whose witnesses state different functions block the pair. `region_monad` mints its `Monad` goal before it imitates. Still open, and the prototype's to settle: what stands where the pair is met before the goal that would state the function waits, a premise written after the argument that mentions it, where the pair either waits for it or takes the guess.
3. **A monad is spelled as a reader can write it.** A bare former is spelled bare; any other as the function its witness states, under the names the family gives its parameters, `(A) => Fwd(Bool, A)`.

**Rejected.** Refusing a witness whose function is not its former's last arguments, in order, where it is declared: every peer's answer where a peer answers at all, Haskell's and PureScript's kinds making it structural, and Lean accepting the instance and never finding it. It enforces the convention where the witness states the fact, so the guess stays an answer made up beside a program that says otherwise, and it refuses a program that runs: with `let M(A: Type) -> Type => Back(A, Nat);`, `Monad/bind(@M, one(), (n) => Monad/pure(@M, n + 1))` is accepted over a witness at `(A: Type) => Back(A, Nat)` and answers `2`. The function a witness is declared at is any function over types, and only the inference guesses (decided by the user on 2026-12-22). Should the imitation's prototype not hold, the design is asked again. **Rejected.** Reading the monad off the witness at a `!` alone, which leaves `Monad/pure`, a lift and every generic call on the guess.

## What it does not take

- **An action that names no monad** is one of its region's monad at a `!`, and of the monad it is embedded into in an embedding written out, as [the decision on `Try` and lifting](../../design/prelude/a-fallible-operation-returns-try-and-bang-lifts-along-declared-edges.md) states, and no stage changes that: an action whose monad is still a hole is not apart from its region's.
- **A lift anywhere but at a `!`**, a region's tail among them, stays written out, as the decision states.
- **What a lint takes for an action.** `classify` (`curios-elab/src/context/sites.rs`) takes a type for an action of its region where one former heads both and a `Monad` witness is declared at it; it guesses no value slot and inserts nothing, and what it asks stays.

## Stages

1. **A hole for a type function is imitated as its awaited witness states**, a prototype first, which settles what is still open in the design. Check: each program refused at `Back` is accepted as at `Fwd`, the `!`, `Monad/pure(1)` and the call of `first`; `Both`'s `!` is accepted; the `Back(Nat, Nat)` action reports the `Monad/Lift` it needs; `curios-elab`'s flex-apply tests stand; and no object of `/std` or the corpus moves, every witness there stating its former's last argument.
3. **A monad is spelled as a reader can write it.** Check: a missing edge from `Fwd(Bool, _)` reads `(A) => Fwd(Bool, A)` and one from `Back(_, Bool)` reads `(A) => Back(A, Bool)`, and the three reports of `curios/src/tests/effects/lift.rs` that hold `Parse(Str)`, `Parse(/std/Bytes)` and `Parse(T)` read the function, each pasted back accepted.
4. **The decision states it.** The sentence of [the decision on `Try` and lifting](../../design/prelude/a-fallible-operation-returns-try-and-bang-lifts-along-declared-edges.md) that the witness says which parameter is the value stands, now of every concept over a type function.

## Verification and retirement

Verified by the programs above. Retired with the decision owning the rule.
