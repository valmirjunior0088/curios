# A loop's value is read off its text before it is searched for

A recursion not shown to end owes a value of what it answers. The compiler searches for one, and reads the loop's own branches only where the search finds nothing. So a correct loop is refused though a branch of it shows a value: by a budget spent on a value nobody wrote, by the order of its parameters, or by the name of a function beside it. Nothing false is accepted, since the certifier types whatever value is found, and nobody is known to meet any of it.

**Its next step is stage 1**, a delivery.

## The rule

**A loop is accepted where any of its branches shows a value of what it answers, or where the compiler can make one from the type or the parameters** (decided by the user on 2026-12-29). A branch is the one place an author writes it, and no syntax is added. Which branch it is, and that branches are read before anything is searched for, is the order the compiler tries things in and no part of the rule: the value is never run.

- **A branch is what the loop answers in tail position**, what follows a `!` included: whoever wrote `match step()! | true => Monad/pure(v) | …` wrote a branch. What it answers is a value where it is typed without what the branch's guard establishes, and names no member that has none.
- **A value keeps what the signature promises.** One that decides a `Sort` the signature leaves to a caller, holds two of them one, or needs levels no assignment meets, is no value of the loop, read or searched for alike, as no definition may decide such a `Sort`. A level is no such promise: nobody writes one, it is worked out from the whole definition, its body included, and a value that orders two of them states that of the loop as a branch answering it does.
- **A recursion is given its values together.** A member whose branch answers another member has a value once that one has, whatever either is named.

## What is wrong today

Shown by `check` on 2026-12-29 at `c63d7c1af3`, each beside a control that comes out the other way. The search is `curios-elab/src/inhabitant.rs`.

### A branch is not read, or read too late

- **The budget goes on a value nobody wrote.** Over `def down(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => down(k) end;` and `struct Ripe: Type { n: Nat, @ok: Holds(down(100000000 - n) == 0) }`, `def wait(n: Nat) -> Ripe => match n == 7 | true => Ripe { n = 100000000 } | false => wait(n + 1) end;` is "budget spent, reducing: `Holds(down(100000000 - 0) == 0)`", the proof for the `0` the search tries.
- **The value found does not serve, and the branch is never looked at.** Over `induct Held(A: Sort): pub Type | held(a: A) end`, `def spin(@A: Sort, h: Held(A), g: (X: Type) -> Held(X), n: Nat) -> Held(A) => match n < 100 | true => spin(@A, h, g, n + 1) | false => h end;` is refused, "this `Sort` can only be `Type`". Control: accepted with `h` after `g`.
- **A branch after a `!` is not read.** `def until(@F: (Type) -> Type, use Monad(F), step: () -> F(Bool)) -> F(Positive) => match step()! | true => Monad/pure(Positive { n = 7 }) | false => until(step) end;`, over `struct Positive: Type { n: Nat, @ok: Holds(0 < n) }`, is refused for having no value. Control: accepted where it answers `Monad/pure(a)` of a parameter `a: A`.
- **The name of a member refuses a recursion.** Over `struct Token: Type { width: Nat, @ok: Holds(0 < width) }`, `def atom(n: Nat) -> Token => match n | 0 => Token { width = 1 } | k + 1 => group(k + 2) end;` beside `def group(n: Nat) -> Token => atom(n + 1);` is accepted, and refused with `atom` renamed `word`: the members stand in the order of their names, and a value names those before it alone (`Settling::close`, `curios-elab/src/totality.rs`).

### A value found breaks what the signature promises

- **A sort.** The `spin` above with no branch, `=> spin(@A, h, g, n + 1)`, is refused the same way, by the order of its parameters.
- **Two sorts held one.** With `g: (X: Sort) -> Held(X)`, `spin` is accepted, and its use at `Held(Yes)`, for `induct Yes: pub Prop | yes() end`, beside a `g: (X: Type) -> Held(X)` is refused: `g(A)` fitted by holding the two sorts one, and nothing says so of `spin`.
- **Levels no assignment meets.** Over `def ty(@Z: Type, _z: Z) -> Type => Z;`, a loop over `g: (X: Type) -> F(X)`, `b: K(ty(g))` and `h: (Y: Type) -> K(Y)` that answers `{F(ty(h)), K(ty(g))}` is refused, "type held in itself", though `(g(ty(h)), b)` is a value. Control: accepted with `b` after `h`.

### The search takes a time that doubles

- **With each level of a type that holds functions.** With `T0` and `U0` each `{ n: Nat, @ok: Holds(n < 0) }`, and at each level both families `| a(f: (Nat) -> T0) | b(f: (Nat) -> U0)` over the one below, a loop at `induct Top: Type | a(x: T14) | c() end` takes 8.2 s, and 0.7, 1.1 and 2.8 s at 8, 10 and 12 levels. What has no value is forgotten under each function (`Search::function`).
- **With each level of a parameter's fields.** With `R0` of one `Nat` and each `Rn` of two fields at the one below, a loop answering its `a: A` beside `t: R20` takes 17 s, 3.7 s with `R18` and under a second with `R14` (`Search::part`).
- **With each function from a type to itself.** A loop at `A` handed eight `(A) -> A` and no `A` takes 12 s to be refused, 2.8 s with seven and 1.0 s with six (`Search::given`, `Search::beside`).

## The design

- **Three readings, over the whole recursion.** What the branches answer, as they are written; then what the search finds, for one member at a time; then what the branches answer with a value put for each thing a branch binds. A member given a value lets the branches that name it be read again, so each is read at most once more for each member its text names.
- **The finished recursion stands in the order its values rest on one another**, a member after those its signature names, as today, and after those its value names. The certifier reads a recursion in the order it is stated, and is unchanged.
- **What a value may not do is asked as each candidate is compared**, so the search goes on to the next: how many sorts the declaration still leaves to its caller, and whether its levels have a model, which the solver answers already (`consistent`, `curios-elab/src/universes/solver.rs`). It is asked only where the comparison moved the solver.
- **The search comes to its end.** A type is not looked for on the way to its own first value. What has no value stays without one under a function whose parameters all have one outside, since that value stands for the parameter in whatever is built with it. A parameter's fields are walked once for each type they have.
- **Nothing the search finds today is given up.** All 87 loops of `/std` and `programs/` have their value from what the type is built of and a parameter as it is; the rest of the search, a field, a function applied, an entry chosen again, serves loops people may write: a server over a monad its caller chooses, a search between two bounds.

## Rejected

- **A form of its own for the value**, as `-> Prime else Prime { n = 2 } => …`, or as ACL2's [`defpun`](https://cs.utexas.edu/~moore/publications/defpun/index.html) takes a witness beside the function: a word of the grammar and a second way to say what a branch says. It would serve a loop whose every answer rests on a guard, which writes one more branch or answers an `Option`, and one that never returns and is handed a value. No loop of the tree needs it, and it can be added later where one does.
- **A value stated once for its type**, as a witness of a concept, which is Lean's `Inhabited` ([Recursive Definitions](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/)), Dafny's [`witness`](https://dafny.org/dafny/DafnyRef/DafnyRef#sec-witness) and PVS's `CONTAINING`. The compiler could name such a concept, as it names `Monad`'s, so that is no reason. But a loop's value is a term over its own parameters, and a concept only loops read has one consumer, which asks for none.
- **A smaller search**, what the type is built of and a parameter as it is. It serves every loop of the tree, and refuses the server and the search between two bounds, each with no branch to show.
- **A value refused where it orders two levels of the signature**, so that a loop is never less general than its signature reads. No other definition is held to that, a loop handed a value of the very type it answers would be told it has none, and no program is known that such an order harms.
- **Each fault mended where it was found**, which moves what the next one reads.
- **The search made complete**, every choice taken back until the declaration closes: the choices multiply, and only the budget would end it.

## What stays out

- **A value the search misses** where another choice would find it: a loop handed `g: (at: Nat, _p: M(at)) -> T` and `m: M(3)`, whose value is `g(3, m)`. Each such program was written to find it, and a branch is its way out.
- **A loop handed a proof that its answer exists**, and no value, is refused still: no term takes data out of a proposition. It is an entry of [the findings](000-findings.md).

## Stages

1. **A branch is where a loop shows its value.** The three readings over the whole recursion, a branch after a `!`, and the order the finished recursion stands in. Check: `wait`, `spin` with its branch and `until` accepted; `atom` and `group` accepted under either name, and two members that only answer each other refused under either; an answer under a guard it needs, one that names the loop and one in a branch that is never taken, each no value; and forty members in a ring, one of which shows a value, read a number of times that grows as the calls between them do.
2. **A value keeps what the signature promises.** Check: `spin` with no branch accepted under either order of its parameters, and its use at `Held(Yes)` with it; the loop at `{F(ty(h)), K(ty(g))}` accepted under either order, and without `b` refused for having no value, never as a type held in itself; and `a_value_that_ties_two_levels_ties_them_as_an_arm_answering_it_does` as it is.
3. **The search comes to its end, and says where it stopped.** Check: sixty levels of functions, `R60` and twenty functions from a type to itself, each in a second or so, and counted at doubled sizes; `f((x) => x)`, and `f(a)` between two bounds, found still; a search that stopped at the choices it may make (`CHOSEN_AGAIN`) told as one that stopped; and a budget spent on the search told with the recursion it was for, and that a branch would show a value.

## Verification and retirement

`curios`'s `tests::rules` over the `totality` files, `tests::recursion` and `tests::universes`; the suites of `curios-elab`; `curios-pipeline`'s `tests::order` and `tests::incremental_*`, since the order of a recursion's members now rests on their bodies; the board's tickets of recursion, each still refused; no verdict of the library moved and no type it publishes; and the library's build within one part in a hundred by its count of instructions.

[A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md) states the rule above in its bullet on how the elaborator finds the value, with what is rejected here. [A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md) states the order of a recursion's members, and `documentation/language.md` the rule in the sentence that a recursion need not end. Then this file is deleted.
