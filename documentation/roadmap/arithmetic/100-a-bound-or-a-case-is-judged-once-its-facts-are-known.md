# A bound or a case is judged once its facts are known

This is a bug: whether a match may leave a case out depends on when a metavariable in a fact is solved, so one program is refused or accepted by the order of its arguments. An omitted bound is judged once its facts are known already, and a case is to be judged as one is.

**Its next step is stage 2, a delivery nothing holds back.** The design is decided. It is read from the code and not prototyped, but for the part of stage 3 that was tried by hand.

## What is wrong today

Each program is refused as written, and accepted both with `n` given and to a callee that takes `known` before `k`. Each has a control that is refused, as it should be: one with no such fact, or one whose `n` proves nothing. All of it is checked on standard input over the code of `de57b319a`. In the first two, `late` is `let late(@n: Nat, x: Nat, k: (h: {at: Nat, ok: Holds(x <= n)}) -> Nat, known: Eq()(n, 0)) -> Nat`. In each, `n` is an unsolved metavariable while the lambda's body is elaborated, and the last argument solves it.

- **A case no row reaches.** `late(x, (h) => match x | 0 => 1 end, Eq/refl())` is refused as a `missing arm`: no arm matches `1`, and the facts "all hold at `x0 = 0`, `? = 1`".
- **What a row's guards leave.** With `match x | y, y == 0 => 1 end` in the lambda, the call is refused as no arm matches "where the guards of `y` fail", and the facts "all hold at `x = 1`, `? = 1`".
- **A constructor no row names, by its arm's facts.** Over a family `Sized: (length: Nat) -> Type` of `empty(): (0)` and `push(@n: Nat, tail: Sized(n)): (n + 1)`, with `s: Sized(m)` and the fact `m <= n` in place of `x <= n`, `match s | empty() => 1 end` is refused for `push`.
- **A constructor no row names, by the facts where the match stands.** `match e end` is refused for `refl` where the lambda takes `e: Eq()(g(x), g(x) + n)` and `known` makes `n` `1`. The arm's own facts hold no metavariable, since the scrutinee is typed as its case there, and state `g(x) <= g(x)`. Beside an unrelated fact `x <= n`, both searches of this case meet the metavariable, and it is the one where the match stands that proves the contradiction. So a case that waits on its arm's facts alone is refused still.
- **A metavariable that nothing solves.** A bound's report is that `n` was not inferred, whether `n` stands in the bound or in a fact. A case's is the `missing arm` above, over a value `n` never has.

## Known

- **A bound waits on its scope.** One the search refuses is parked while its statement or its scope holds an unsolved metavariable, at its insertion and at each retry (`insert_auto_argument` and `attempt_discharge`, `curios-elab/src/elaborate/apply.rs`). What the scope holds is stated once (`HeldFrames::terms`, `curios-elab/src/context/frame.rs`) and read down through solutions; it wakes the bound, and is not held together with what its statement holds (`Solutions::park`, `curios-elab/src/context/solutions.rs`). The bound is retried in the frames its slot was born in, under its own guards and refinements, and a refusal is kept with the slot for its report (`note_refusal`). A refused search undoes what it solved (`entail`), so a retry that refuses moves nothing, and the drain, which goes on while anything does, ends.
- **A case waits on nothing.** Where no arm reaches a case, `unreached` (`curios-elab/src/elaborate/matrix.rs`) asks `entail` for `False` and refuses at once where it is not proved. It has three callers: `case`, for a case no row reaches; `failed`, for what a row's guards leave; and `unnamed`, for a constructor no row names.
- **`unnamed` asks twice.** Where the arm's search refuses, it asks again where the match stands, for what the scrutinee's own type states there. That proof names the scrutinee at a type it does not have in the arm, so it is bound outside, by a `let` around the match (`Contradiction`).
- **A case left to no arm is an omitted bound at `False` already.** `unreached` says that a leaf is closed over "the proof an omitted bound at `False` is given", and `absurd` (`curios-elab/src/elaborate/match_.rs`) takes any term at `False` for it.
- **A refusal does not say all that the search looked at.** It lists each fact that the search considered and each that it could not read (`Refusal`, `curios-elab/src/entailment/report.rs`). One that states neither a decision, an empty proposition nor an equation at a carrier, as an equation at a type not known yet, is passed over and is in neither list (`Reader::proposition`, `curios-elab/src/entailment/facts.rs`). This was read and not probed.
- **Four of the places that ask `entail` decide a verdict**: a bound's insertion and its retry, `unreached`, and `unnamed`'s second search. `conjoined` and `equated` (`curios-elab/src/entailment.rs`) hand back the refusal of the search they make inside another. `curios-elab/src/suggest.rs` answers a report, and `proved_there` (`curios-elab/src/written.rs`) says how a term is written.
- **A lambda waits for less.** It is postponed where a domain it is expected at reduces to a metavariable, or where its codomain holds one that the result gives (`curios-elab/src/typing.rs`). The tuple type above is neither. Where `k` takes `h: Holds(x <= n)` itself, the lambda waits, and the call above with a case no row reaches is accepted.
- **A second name keeps the scrutinee's outer type.** With `n` given and the arm written by hand, `let c = e; match e | refl() => match prove(@False) end end` is accepted by both checkers, with `c`'s type written or not. With no `c` it is refused, and so it is where the equation holds, over facts that name `c`.
- **No decision says when a case is judged.** [A bound that follows from the facts in scope](../../design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md) says it of a bound, whose refusal stands only where nothing the search read is open. It runs its search at "a case a match leaves to no arm" too, and rejects "running after the item closes", which would lose the guards. [Conversion is one relation in both checkers](../../design/soundness/conversion-is-one-relation-in-both-checkers.md) holds that "undecided is not refused", since a refusal "makes a program's fate the order its parked work woke in". It says so of a check that would have parked, and a case never does.

## Decided

- **One rule holds for a bound and a case: a search that refuses waits while its statement or its scope holds an unsolved metavariable.** It is asked again as one is solved, where its slot was born. A search that proves its goal is taken at once, whatever its facts hold, and one that refuses with nothing left to wait on refuses as it does today.
- **What it waits on is its whole scope**, as a bound does (`HeldFrames::terms`): the type of each binder, a `use` premise's among them, what each local definition and each refined variable stands for, and each guard with its case. Whatever a step of the search reads of the scope is there, a fact it passes over among it, so no step has to say what it met.
- **A case waits as an omitted bound at `False` does.** The leaf takes a slot that `absurd` closes it over, so the arm stands and elaboration goes on. The slot holds what the case says of itself: its value, and the guards that failed or whether its family is indexed. Its refusal is the `missing arm` at the match, over the facts as they then read.
- **A case is searched once, in its arm.** Where a constructor is left to no arm, the compiler binds the scrutinee once more, by a `let` around the match at the type it has there, and the arm's search reads that type's statement beside its own facts. The search where the match stands goes, and `Contradiction` with it. This generalizes no motive and applies no match, and the match is already wrapped in a `let` for the proof this one replaces.
- **A metavariable that nothing solves is what is reported**, for a case as for a bound, and no counterexample gives one a value.
- **Where no work may park**, inside an oracle, a case declines as a bound does, and the oracle has judged nothing.

## Weighed against it

- **The facts a refusal lists** are fewer to watch, and leave out the one that is passed over until its type is known.
- **The metavariables the search meets, handed back with its refusal**, are fewer to watch as well. Every step that reads the scope has to note them and every search made inside another to pass them on, the lookup of an equation's laws among them, and one left out makes a refusal final again.
- **The arm's search alone, or its slot first**, refuses the last two programs of a constructor that no row names.
- **The finished match waits behind a placeholder**, its arms elaborated and both searches kept. It is a second way to wait, and whatever reduces the match waits too.
- **The whole match waits.** What its arms solve would wait with it, and so would what reads its type, for one case that has no arm.
- **A lambda waits wherever a domain holds a metavariable.** Its body is often what solves one, so programs accepted today would wait for what never comes. It would do nothing for a fact that enters scope another way.
- **Each is judged as its declaration closes.** The decision rejects that of a bound. A slot's frames keep the guards, and a solution found earlier would still come too late for what waits on it.
- **The report says to give `n`.** The refusal would be clearer, and still follow the order of the arguments.

## Open

- **Which scrutinees are bound again.** A variable is typed as its case in its arm, so its outer type has to be kept. Neither an expression nor a payload that an inner match takes apart was tried. Whether the `let` is written for every such match, or only where its type states a fact, decides which stored records move.
- **How a recursive group's slot counts in a case's scope.** A bound waits on one its scope holds as on any other metavariable. One whose statement waits on such slots alone is asked at once, and asked again as they are filled.
- **What the slot of a case is born as**, and whether its parked work is a bound's with a site of another kind, which is the likely form. An unsolved one must never be reported as an omitted argument.
- **What a case's retries cost.** A failed search is made again at each solution of what it watches, and some will not help it. A bound's were counted over `/std`, and a case's were not.

## Stages

2. **A case waits as a bound does**, for `case`, for `failed` and for the arm's search of `unnamed`. Check: the programs of those three are accepted whichever argument comes first, and the certifier accepts what they store; each control is a `missing arm` over facts in which `n` has its value; and with `n` never solved, `n` is what is reported, and no arm.
3. **A case is searched once**, as *Open* settles which scrutinees are bound again. Check: `match e end` above is accepted whichever argument comes first, alone and beside the unrelated fact, and refused where `n` is `0`; what the second search accepts today is accepted, by both checkers; and each record of `/std` that moves is named and argued.

## Verification and retirement

Each program above is accepted whichever argument comes first. A case that its facts do not settle, once they are known, is refused as it is today, and no counterexample gives a metavariable a value it does not have. After stage 2, `/std`'s stored images are the bytes they were. The specification is retired with the rule for a case stated beside the bound's in [A bound that follows from the facts in scope](../../design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md), and the match's `let` where that decision or the matrix compiler's documentation says how such a case is closed.
