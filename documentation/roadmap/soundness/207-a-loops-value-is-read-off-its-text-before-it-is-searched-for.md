# A loop's value is read off its text before it is searched for

A recursion not shown to end owes a value of what it answers, and the compiler takes the first one a search meets, in an order the author does not see, before it reads the one the loop's own text may show. So a correct loop is refused by the order of its parameters or by the name of a function beside it, is made less general than it was written, or takes a time that doubles with each level of its types, and its author cannot help it. Nothing false is accepted, since the certifier types whatever value is found, and nobody is known to meet any of it: each program below was written to find it.

**Its next step is a decision**, the question below. The rest is written for the answer recommended.

## The question

**Where the compiler finds no value for a loop, or a wrong one, may the author write it, and where?** They can today, in one place: a branch of the loop that answers one. `up` is accepted for its `Positive { n = 7 }`, and refused with that branch taken out:

```crs
struct Positive: Type { n: Nat, @ok: Holds(0 < n) }
def up(n: Nat) -> Positive => match n == 7 | true => Positive { n = 7 } | false => up(n + 1) end;
```

But the branch is read last, once the search has found nothing. Where the search finds a value that does not serve, the author's own is never looked at. Shown on 2026-12-28 by `check`: `spin` is refused, "this `Sort` can only be `Type`", with `h` standing in it, over the `Held` of the first program below. Control: accepted with `h` after `g`.

```crs
def spin(@A: Sort, h: Held(A), g: (X: Type) -> Held(X), n: Nat) -> Held(A) =>
    match n < 100 | true => spin(@A, h, g, n + 1) | false => h end;
```

- **Recommended: the branch is the one place, and it is read first.** No new form. What the loop answers in a branch, resting on no guard and on nothing the branch binds, is its value, and the search is for a loop that shows none.
- **The other: a form of its own as well**, a value between what the loop answers and its body, which is typed and never run: `… -> Held(A) else h => spin(@A, h, g, n + 1);`. It serves a loop the search fails and that has no such branch to write, one that never returns, or whose every answer rests on a guard. With the branch alone, that author adds one the program does not need, which runs if its case is met. It costs a word of the grammar, a second way to say what a branch says, and a rule for a loop that has both.

An effect's loop, a server's, needs neither: `Io` has a value at every type. What would change the recommendation is a program somebody wrote whose loop has a value, no branch that shows it, and a search that misses it.

**What the decision says today** ([A recursion not shown to end answers a type that has a value](../../design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md)). It says "with no pragma and nothing for an author to write" of another matter, that a loop is never unfolded: the peers mark such a function by a word, and here its body tells. That reason holds, and neither answer touches it. Of the value it says that the elaborator finds it, "and nothing rests on how", and that an arm is tried where the type and the scope give none. For what the scope gives, coming late has a reason, that it may tie a level to a parameter's. It is no reason against an arm: what an arm answers was typed where it stands, so the declaration holds what it asks already.

**Lean**, the one peer with this rule, asks that what a `partial` function answers be inhabited ([Recursive Definitions](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/)). It searches as Curios does, a parameter first and then an instance ([`MkInhabitant.lean`](https://github.com/leanprover/lean4/blob/master/src/Lean/Elab/PreDefinition/MkInhabitant.lean)), and where it finds none the author declares an instance of `Inhabited` or `Nonempty` for the type. It never reads the function's own branches. So its author can always write the value, outside the function; here that would have the compiler name a concept of the library.

## What is wrong today

Shown by `check`, on 2026-12-27, and the first three on 2026-12-28 at `f1cadd6d23`. The search is `curios-elab/src/inhabitant.rs`.

### The first value met is the one taken

- **The order of the parameters refuses a loop.** The innermost parameter is asked first, and a value is kept once it is compared (`Search::fitting`), where what it asks of the levels and the sorts is met only as the declaration closes. The report is then of something else.
  - A sort. Over `induct Held(A: Sort): pub Type | held(a: A) end`, `def spin(@A: Sort, h: Held(A), g: (X: Type) -> Held(X), n: Nat) -> Held(A) => spin(@A, h, g, n + 1);` is refused, "this `Sort` can only be `Type`, its declaration decides it". Controls, each accepted: `h` after `g`, no `g`, and the body `h`.
  - A level. Over `def ty(@Z: Type, _z: Z) -> Type => Z;`, `def spin(@F: (Type) -> Type, @K: (Type) -> Type, g: (X: Type) -> F(X), b: K(ty(g)), h: (Y: Type) -> K(Y), n: Nat) -> {F(ty(h)), K(ty(g))} => spin(@F, @K, g, b, h, n + 1);` is refused, "type held in itself", though `(g(ty(h)), b)` is a value. Control: accepted with `b` after `h`. Without `b` it has no value, and is told the same in place of that.
  - A value remembered with nothing of what it asked (`Search::made`). Over `induct Under(B: Type): Type | under(b: B) end` and `induct At(A: Type, x: A, B: Type): Type | at(b: Under(B)) end`, a loop over `h: (Y: Type) -> K(Y)`, `b: F(ty(h))`, `wb: W(ty(h), b)`, `g: (X: Type) -> F(X)`, `k: (X: Type) -> W(X, g(X))`, `a: F(ty(h))` and `n`, answering `{x: F(ty(h)), At(F(ty(h)), x, K(ty(g))), W(ty(h), x)}`, is refused, "type held in itself". Control: accepted with `b` and `wb` after `a`.
  - A part with no value sends the search back only to the parts its type names (`Search::fill`), where another may have asked the reverse. A loop over `h`, `a: F(ty(h))`, `g` and `n` answering `{F(ty(h)), K(ty(g))}` is refused the same, though `(a, h(ty(g)))` is a value.
- **A loop is made less general than it was written.** With `induct Yes: pub Prop | yes() end` and `def spin(@A: Sort, h: Held(A), g: (X: Sort) -> Held(X), n: Nat) -> Held(A) => spin(@A, h, g, n + 1);`, the use `def used(h: Held(Yes), g: (X: Type) -> Held(X)) -> Held(Yes) => spin(@Yes, h, g, 0);` is refused, `g` expected at `(X: Prop) -> Held(X)`. Nothing says so of the loop: `g(A)` fits by holding the two sorts to be one. Controls, each accepted: `h` after `g` throughout, the body `h`, and the program without `used`. The same over two levels is not shown.
- **An argument only a later one tells is not found.** `def spin(@T: Type, @M: (Nat) -> Type, g: (at: Nat, _p: M(at)) -> T, m: M(3), n: Nat) -> T => spin(@T, @M, g, m, n + 1);` is refused for having no value, where `g(3, m)` is one, and its author is told to add a parameter they do not need. `Search::fill` gives arguments from left to right, and never asks `_p` with `at` open. It is the same over a type: `@M: (Type) -> Type`, `g: (X: Type, _p: M(X)) -> T` and `m: M(Nat)`. Controls, each accepted: `m: M(0)`, `m: M(k)` under a parameter `k: Nat` before it, and `m: M({})` over a type.
- **The name of a member refuses a recursion.** Over `Positive`, `def one(n: Nat) -> Positive => match n == 7 | true => Positive { n = 7 } | false => other(n + 1) end;` beside `def other(n: Nat) -> Positive => one(n + 1);` is accepted, and with `other` renamed `again` it is refused, `again` having no value. The members stand in the order of their names, and a value names those before it alone (`Settling::close`, `curios-elab/src/totality.rs`).

### What is remembered does not say what it rests on

So an answer is thrown away where it still holds, or kept as if it said more than it does.

- **Checking doubles with each level of a type.** With `T0` and `U0` each `{ n: Nat, @ok: Holds(n < 0) }`, and at each level both families `| a(f: (Nat) -> T0) | b(f: (Nat) -> U0)` over the one below, `def spin(n: Nat) -> Top => spin(n);` at `induct Top: Type | a(x: T14) | c() end` takes 8.2 s, and 0.7, 1.1 and 2.8 s at 8, 10 and 12 levels. Control: with `a(x: T0) | b(x: U0)` in the functions' place, 0.2 s at 60 levels. What has no value is forgotten under each function (`Search::function`).
- **A parameter's parts are read down every path.** With `R0` of one `Nat` and each `Rn` of two fields at the one below, `def spin(@A: Type, a: A, t: R22, n: Nat) -> A => spin(a, t, n);` takes over 20 s, and under a second with `R14`. A type whose parts held no `A` is not remembered (`Search::part`, `Search::within`).
- **Functions from a type to itself are tried in every order.** `def spin(@A: Type, f0: (A) -> A, …, n: Nat) -> A` handed eight of them and no `A` takes 3.5 s to be refused, and under a second with seven (`Search::given`, `Search::beside`). Control: with an `a: A` beside them it is accepted at once.
- **A search that stopped is told as one that found there is none.** `struct Seven(p: Nat): Type` of seven numbers `a` to `i` and `@ok: Holds(p + b + c + d + e + g + i <= a)`, answered by a loop, is refused for having no value where `a` is declared first, and accepted where it is last. One search chooses again 1024 times at most (`CHOSEN_AGAIN`), and `Error::NoValue` does not say that it stopped. Nor does it say that the proof of a field was refused by a search that stopped itself (`Search::proof`): at its bound on derived rows, shown on 2026-12-29 by a field `@ok: Holds(a + b + c <= 45)` where the facts say each of the three to be one of sixteen numbers, the same being accepted where they say one of two; or, by reading, with something left uncomputed. One that spends the budget says "budget spent" at a type, and nothing of the recursion.

## The design

- **The text first.** Of a member's arms, the first answer that is a value of what it answers, and names no arm's binder and no member it may not, is its inhabitant. Then the search, and last the arms' other answers, at a value for each binder, as today. An answer that fits outside its arm only by asking more of the levels or the sorts than the declaration holds waits for the search.
- **The search need not find every value.** It is written for the loops people write, and what it misses has a way out that is the loop's own. So a value it misses is not by itself a defect, and no rule is added to it for one nobody met.
- **A value that asks nothing comes before one that does.** At each type, the search first passes over whatever moves the levels or the sorts (`UniverseStateToken::requires_the_same_as`), and only where nothing is left takes one that moves them. The first kind is remembered; the second is forgotten as what it solved is taken back. Each type is asked twice at most.
- **What is remembered carries what it rests on**, as a type kept out by a former being built does already (`Search::kept_out`), and is forgotten when that is left and not before.
- **A loop's value must be answered, and the proofs in it only help.** So the search is the declaration's budget's, and the proof of a field the allowance's, as [A question that only helps ends no program](206-a-question-that-only-helps-ends-no-program.md) states. A proof is asked on more only once no other choice of entries is left, since until then its refusal does not stand. The cap on choices stays beside both: without it, a type with no value would take the whole allowance to be refused.
- **The certifier is unchanged.** It types the value a member states, whoever chose it (`check_inhabitant`, `curios-cert/src/certifier/module.rs`), and takes no rule here. An arm's answer costs it at most one more typing of a term it types already.

## Rejected

- **Each entry mended where it was found.** Eight changes or more, most of them in `Search::fill`, `Search::fitting` and the two tables, where each moves what the next one reads. The first of them has already come to one rule in four places, its size unknown, and the author still has no way out of the next value the search misses.
- **A value written as a witness of a concept**, as Lean's is: the compiler would name a concept of the library, and it would be one value for a type, where a loop's is a term over its own parameters.
- **The search made complete**, every choice taken back until the declaration closes: the choices multiply, and only the budget would end it.
- **The search gone, and the text alone**: a loop over `Io`, a number or an `Option` would need a branch it has no use for.

## What stays out

A loop handed a proof that its answer exists, and no value, is refused still: no term takes data out of a proposition, so there is nothing for an author to write either. It is a question for the certifier, and stays an entry.

## Stages

1. **The text first.** `Search::member` reads the arms ahead of the search, as the design states. Check: the `spin` of the question accepted, with `h` before `g` and after; `used` accepted over a `spin` with such a branch; the loops at `T14`, over `R22` and over eight functions, each with a branch that shows a value, checked in the time of their controls; an answer under a guard it needs, one that names the loop and one that names what its arm binds, each judged as today. Count what the library and the programs take in each checker, before and after, since the value kept is now the author's term.
2. **A member's name decides nothing.** A member left without a value is asked again as one its text names is given one, that name read as the value found for it, over the effects' carriers that value rests on. Check: `other` and `again` both accepted; two members that only answer each other refused under either name; a value found through an `Io`; and forty members in a ring, one of which shows a value, asked a number of times that grows as the calls between them do.
3. **A value that asks nothing first.** Check: each refused program of the first two items accepted under either order, the level's without `b` told that it has no value; and, accepted today, a loop over `h`, `a: F(ty(h))`, `g` and `n` answering `{x: F(ty(h)), At(F(ty(h)), x, K(ty(g))), Eq()(x, a)}`, and one whose only value ties two levels. One the declaration could not close with is told as no value, and never as a fault in a call its author did not write.
4. **What is remembered carries what it rests on.** A type without a value stays so under a function whose parameters all have one outside; a walk of a parameter remembers the types whose parts held nothing, until a function is applied, and none under which a structure was left unopened; and a type is not asked for on the way to its own first value, but under a lambda and for a second one. Check: 60 levels, `R60` and twenty functions, each in a second and counted at doubled sizes; a number between two bounds a function is handed, `f((x) => x)` and `f(a)` found still.
5. **A later argument tells an earlier one, and a search that stopped says so.** An argument a later one's type names, and nothing has settled, is left open while the later one is looked for, after what is built of its type and ahead of what the scope gives. The refusal says where the search stopped, at its cap or at a proof that ran out, which it names; a spent budget names the recursion and what it answers; and each says that a branch would show a value. Check: `m: M(3)` and `m: M(Nat)` accepted; `Seven` with `a` first says that the search stopped; a type whose one value needs a proof too long to compute names that proof; and a type with no value says neither.

## Verification and retirement

`curios`'s `tests::rules` over the `totality` files and `tests::universes`, the board's tickets of recursion, each still refused, and no verdict of the library moved. The order in which a value is looked for goes to the decision named above, whose bullet on how the elaborator finds it is restated by stages 1, 3 and 5 as each lands. What the author writes goes to `documentation/language.md`, where it says that a recursion need not end. Then this file is deleted.
