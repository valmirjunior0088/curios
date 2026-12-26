# A recursion not shown to end is asked for a value and nothing else

**Two older rules ask of proofs and types what the value rule already answers, and refuse correct programs for it.** A recursion not shown to end is never unfolded by either checker, and its answer must be of a type that has a value, so whatever a proof concludes of it holds of a function that returns. Proof totality and type totality, written before that rule, go on refusing any proof or type that reaches such a recursion, and each place where they decide what "reaches" means is a finding of its own. **It is taken first of this area's specifications, and its next step is stage 1, which waits for nothing. Stage 2 waits for a hunt of two charters. What its argument needed of the language is there: [Only a declaration recurses](../../design/surface/only-a-declaration-recurses.md), so a loop always has a name and is handed all it reads.**

## What is wrong today

Eight findings have one cause: a program refused, or answered differently from its twin, by one of the two older rules alone.

**1. Spelling decides whether a proof must end.** Over

```crs
let spin(n: Nat) -> Nat => spin(n);
let mk(_n: Nat) -> True => True/qed();
let Q(_p: True) -> Type => Nat;
let get(n: Nat) -> Q(mk(n)) => n;
```

`let read(_k: Nat) -> Nat => get(spin(0));` is accepted and `let read(_k: Nat) -> Nat => let g = get(spin(0)); g;` is refused. Control: accepted with `spin` total. The author wrote no proof: elaboration copied the type of `get(spin(0))` into the term. The same holds of a `match` handed on, a lambda, a bare name that takes a hidden parameter, an empty list literal and a structure update.

**2. A tuple holding a type is refused and a structure holding one is accepted.**

```crs
let d(n: Nat) -> {carrier: Type, size: Nat} => match n | 0 => (carrier = Nat, size = 0) | _ => d(n) end;
```

is refused, "the recursive definition `d` is a type position", and the same over `struct Held: Type { carrier: Type, size: Nat }` is accepted. Control: with `| p + 1 => d(p)` both are accepted.

**3. A number the program has already computed.**

```crs
let outer(x: Nat, k: Nat, e: Eq()(x, Nat/sqrt(k))) -> Nat => match e | refl() => x end;
let moved(n: Nat) -> Nat => let r = Nat/sqrt(n); match n | 0 => r | _k + 1 => let _p: Holds(r <= r) = Nat/le/refl(r); r end;
```

Both are refused by the certifier alone, as a proof that reaches `/std/Nat/sqrt_from`, the loop `Nat/sqrt` calls. Controls: accepted with a division by 2 for `Nat/sqrt`, and `moved` with `_p` above the match.

**4. A loop only the hypothesis's type names.**

```crs
let _t(x: Nat, k: Nat, e: Eq()(x, Nat/sqrt(k))) -> Eq()(x, x) => match e | refl() => Eq/refl() end;
```

is refused as a proof that reaches `/std/Nat/sqrt_from`, the loop `Nat/sqrt` calls. Control: with `k / 2` it is accepted.

**5. A loop bound by a `let`.** Over `let loop(k: Nat) -> Nat => loop(k);`, `let same(e: Nat) -> Eq()(Str, Str) => match e | 0 => Eq/refl() | _ => Eq/refl() end;` and `cast`, which crosses an `Eq()(A, B)`, in an arm of `match n`:

```crs
let g = Holder { run = (k: Nat) => loop(k) }; cast(same(g.run(n)), "looped")
let g = (k: Nat) => loop(k); cast(same(g(n)), "looped")
```

The first, with `struct Holder: Type { run: (Nat) -> Nat }`, compiles and prints `looped`; the second is refused. Control: with `loop` answering a family of no constructors both are refused, for having no value.

In a type, which no run computes, the `let` decides the other way. Over the same `loop`, `let same(e: Nat) -> Eq()(e, e) => match e | 0 => Eq/refl() | _ => Eq/refl() end;` and `struct Held(n: Nat, p: Eq()(n, n)): pub Type { x: Nat }`:

```crs
let T(_u: {}) -> Type => let e: Nat = loop(0); Held(e, same(e));
let T(_u: {}) -> Type => Held(loop(0), same(loop(0)));
```

The first is accepted and the second is refused, "a proof in `T` reaches `loop`".

And the type a `let` is given decides it by when it is known. Over the same `same` and `let spin(@A: Type, use Number(A), k: Nat) -> A => spin(k);`:

```crs
let kept(n: Nat) -> Nat => match n | 0 => 1 | _ => let e = spin(n); let _: Eq()(e, e) = same(e); 2 end;
```

is refused, "a proof in `kept` reaches `spin`", by the elaborator alone, which asks whether `e` is computed before the line below it has given `e` its type. Controls: with `let e: Nat = spin(n);` it is accepted, and unannotated where `spin` ends.

**6. A proof found over a library function.**

```crs
let row(n: Nat) -> Nat => let _p: Holds(Nat/sqrt(n) <= Nat/sqrt(n) + 1) = prove(); n;
```

is refused, "a proof in `row` reaches `/std/Nat/sqrt_from`, which is not known to terminate", a private function of the library that the program never names. Control: with `n / 2` for `Nat/sqrt(n)` it is accepted. A loop is a declaration beside the function that runs it, so every library function with one is met this way. A `let` written for the call does not avoid it: with `let s = Nat/sqrt(n); let t = Nat/sqrt(y);`, in the arm `k + 1` of `match s` under `match s + t < 10`, a bound `k < 9` is refused in the same words, and accepted with `y / 2` for `Nat/sqrt(y)` (seen on 2026-12-26 with the compiler built from `40193873b`). The search reads the guard's sides off its reduct, where `t` is its value already (`guards`, `curios-elab/src/entailment/facts.rs`), so the proof names the call; one that names the `let` would be accepted, since a proof is refused for the calls it is written with.

**7. The last arm typed decides whether a loop is a proof.** Over `let spin(@P: Type, t: P) -> P => spin(@P, t);` and `let S(c: Bool) -> Type => match c | false => Type | true => Prop end;`, `let g(c: Bool, P: S(c)) -> Nat => match c | false => let _at(x: P) -> Nat => let _y: P = spin(@P, x); 0; 1 | true => 2 end;` is refused, "a proof in `g` reaches `spin`, which is not known to terminate", where `P` is data. Control: with `S` a `Type` in both arms it is accepted. The elaborator classes what it recorded once the declaration is over, each local at the type it was last assumed at (`checked_proof_positions`, `curios-elab/src/totality.rs`), where the certifier classes each where it stands.

**8. A proof in an arm no value takes.** Over `let spin(n: Nat) -> Nat => spin(n);`, `let leave(n: Nat) -> Io(Nat) => Io/pure(spin(n));` and `let lemma(_x: Io(Nat)) -> True => True/qed();`, `pub let p: True = match true | true => True/qed() | false => lemma(leave(0)) end;` is refused by the elaborator alone, "a proof in `p` reaches `spin`". Control: with `True/qed()` in both arms it is accepted. The certifier types no arm its scrutinee's value rules out.

**A sentence of the decision is false with them.** [Totality of the erased program](../../design/soundness/totality-of-the-erased-program.md) argues by "the function that answers as the recursion does where that returns, and that value elsewhere". Over the entry's `forever`, every answer of a function is 1 while its proof states that one is 0: true of the function the proof is about, and not of the run. The argument below replaces it.

**Patching each of the first six** adds an answer to the first that the certifier would have to trust, a case for structures, an argument that a type inside a proof may be passed over, a mark on a `let` and another on a solved variable, and a way for a report to climb from a library's private loop to the name the program wrote. All but the last are one more reading of "reaches".

## The rule

> **A recursion the checkers unfold must descend. Any other must answer a type that has a value. A member's type names only what stands before it.**

Nothing else is asked of a proof or a type for what it reaches.

- **What unfolds is unchanged.** A recursion shown to end unfolds; one that is not stands for nothing in every judgment, in its unit and in every unit that reads its record.
- **The value rule is unchanged.** The certifier builds a value of each member's type and types it, and refuses the recursion where it builds none.
- **The last clause is new to the certifier, and the elaborator holds to it already**: it settles the types of a recursion one after another, before any body, a member after each its own type names, and refuses two types that need one another ([A declaration is a function of what it reads](../../design/compilation/a-declaration-is-a-function-of-what-it-reads.md)). `check_group` (`curios-cert/src/certifier/module.rs`) assumes every member before it types any signature, "because one member's type may name any other". It types each signature first and assumes its member after, so a type that names a later member, or its own, names nothing in scope. It holds for every group, one that descends included.
- **A loop stands in no term**, in a program or in Curios/Core: a recursion is a declaration in both, and a term names it. Nothing has to refuse one, there being no form for it.

## What is refused afterwards

| Program | Refused by | Words |
| --- | --- | --- |
| a loop answering `False`, `Empty` or any type with no value | the value rule | "`f` is not shown to end, and no value of what it answers, `Empty`, was found", with the parameter that would give it one, as today |
| `let Bad: Prop = (Bad) -> False`, a proof that goes round in a circle at a statement with no value | the value rule | the same |
| `let T: Type = T`, `let b: True = b`, `let Tree: Type = {Nat, List(Tree)}` | the elaborator, untrusted | an evaluation cycle: a value may mention itself only under a lambda. Harmless were they accepted |
| declarations whose types name each other | the elaborator; in forged Curios/Core, the last clause | a declaration cycle |
| a recursion shown to end, one of whose calls is found only while typing it and does not descend; no program is known to be one, each such call being one a body writes, which the shared walk reads | the certifier, as today | "a call found while typing the recursion at … does not descend, though the recursion was shown to end" |

`reads_itself` (`curios-elab/src/totality.rs`) holds the third row for one member today, as the wording of a proof totality refusal. It becomes a check of its own, over every member of a recursion.

`NotTotal` and `NotDescending` leave the certifier, and `PartialInErasedPosition` the elaborator.

## Why it is sound

Each step can be attacked by itself.

1. **Both checkers treat a loop as an unknown constant of its type**, so every step a checker takes is still that step with a closed value in the loop's place. Neither opens it, whatever is asked. So a step they take holds of anything of that type put in its place.
2. **A value of its type exists**: the certifier built one and typed it. `Io`, a box, a latch and a handle are the one fact taken without a term, as the decision states.
3. **It is one closed term for a whole declaration.** Only a declaration recurses, so a loop is handed as parameters everything it reads, and its value is a term over its own parameters. No constant that chooses a value is needed. *This is why the rule waited until no block could hold a loop.* A loop inside a term could take its value from a local its text never mentions: in `(_y: A) => (let l(u: {}) -> A => l(u); l(()))` the value is `_y`, yet applied to `a` and to `b` both sides are the same `l(())`, so `Eq/refl()` would prove the function constant at every `A`. If every type has a constant endofunction then every type has decidable equality ([Kraus, Escardó, Coquand and Altenkirch, Theorem 7.2](https://ar5iv.labs.arxiv.org/html/1610.03346)), so the plain argument fails there.
4. **The values are chosen in order.** A value may name what the type names, by an argument read off it (`read_off`, `witness.rs`), so a type naming its own loop could be given a value made of the loop. The last clause leaves only what stands before.
5. **A loop is held equal to itself alone, at the same levels and arguments, so one value serves it everywhere.** A loop stands as its name everywhere, and two recursions are compared by their bodies only where both are shown to end: a checker hands a comparison no member of any other (`Member`, `curios-core/src/member.rs`).
6. **So a closed proof of `False` that names loops gives one that names none.** What is assumed is that Curios without loops is consistent, which is assumed today.

**Of a run**: a run that ends makes finitely many calls, so cut each loop at a depth past them all, where it answers its value. A group's members are cut the last first: a member's type may name those before it, so the last is cut for any functions in their places, then the one before it over that cut, and so on, and each cut has the type its member states. Outside the group every call meets one cut. Inside a body the calls meet a shallower one, and nothing a body proves of it leaves the body, since no member's type names itself or a later member. What is proved of the loop holds of the cut, since no checker opened it, and the run gives the answers the cut gives. This is the paragraph the decision takes in place of the false sentence.

**What was tried against it.** By a run of the compiler:

- declarations whose types name each other, giving a number equal to its own successor, are refused as a declaration cycle, which `two_types_of_a_recursion_that_need_one_another_are_refused` (`curios/src/tests/recursion/cycle.rs`) holds:

```crs
induct Is: (Nat) -> Type | is(n: Nat): (n) end
let get(@k: Nat, x: Is(k)) -> Nat => match x | is(n) => n end;
let a(u: {}) -> Is(get(b(())) + 1) => a(u);
let b(u: {}) -> Is(get(a(()))) => b(u);
```

Control: `a(u: {}) -> Is(5)` is accepted.

By reading, and holding: a loop through a witness, which owes a value of its concept with its laws; one member at `Prop` and one at `Type`; a proof about a loop whose signature names the proof; a family over a folded type function, which positivity reads at `Mixed`. Not run: the same knot through one loop's own type, forged in Curios/Core, with and without the last clause.

**The steps trusted least.**

- *A closed match on a proposition of one constructor fires outright* ([Prop is strict, proof irrelevant and definitionally K](../../design/theory/prop-is-strict-proof-irrelevant-and-definitionally-k.md)), on the ground that a closed proof is total, and a closed proof may now be a loop. The value put in a loop's place is a closed term, so the match stays closed and the same rule fires at the same instance. For a loop inside a term it would not have held, since its value could be a local. It needs that no pure operation reads a value of an effect's carrier, which is read off the signature table before the rule lands.
- *The search for a value becomes the only guard* where two checks stand today. A wrong value there is a proof of `False`.

## What it takes out of the certifier

Code lines, comments, blank lines and tests apart, at `893a4c968`, where a recursion in a block has gone and every mark of a term that enclosed one with it.

| Where | What | Lines |
| --- | --- | --- |
| `curios-cert/src/certifier/positions.rs` | the file, but for the flag that a reading is under way (`suppressed`, `hold_for_reading`), which `Calls` reads and takes | 65 |
| `certifier.rs` | `record_checked` 14, `close_over_group`, `positions_recorded`, `take_checked` and `compute` 3 each; `NotDescending` and `NotTotal` with their words 16; fields and module lines 5 | 47 |
| `certifier/scope.rs` | `recorded` 14, `compute` 6; two fields and what fills them 4 | 24 |
| `certifier/infer.rs` | four places that record a position, and the one that marks a `let` computed | 7 |
| `certifier/by_value.rs` | `binds_a_value` | 11 |
| `certifier/module.rs` | the sort gate 13, the positions closed over a group 5, what `state_definition` drains 4 | 22 |
| `obligation.rs` | `check_positions` 31, `Totals::partial` 4 | 35 |
| `recheck.rs` | the two calls and what they drain | 13 |
| `curios-analysis/src/erased.rs` | `reached_as_reduced`, `Reading`, `spine_scrutinee` | 67 |
| `curios-analysis/src/totality.rs` | `yields_a_sort_where` | 23 |
| **Total** | | **about 315** |

**What stays**: `erased_half` and `bears_proof`, which state what erasure deletes; `Totals`, the verdict each definition is filed with; the search for a value; and what `check_group` answers of a recursion, that it ends or not, by which its definitions are filed `Unfounded` and unfold to nothing.

In the elaborator, untrusted, `check_type_totality`, `check_proof_totality`, `checked_type_positions`, `faults` and `report` go (`curios-elab/src/totality.rs`), and `type_positions` (`totality/reach.rs`), with `Context::record_label` and what only they read. `checked_proof_positions` stays for the settled places it files.

## What it costs

- **One guard where there were two.** Today a wrong value and an older rule must both fail.
- **A proof may rest on a function that never ends.** The program goes on where running that proof would not have ended, and what it states holds of the loops cut past that run's depth, which the run cannot tell from them. It may be false of the answers the run would have gone on to give, as `forever` shows. The decision's "every proof is total, so the expression would have returned" becomes "what is dropped has a value".

## How peers answer it

Lean states the same rule for `partial`: such functions "are treated as opaque constants by the kernel and are neither unfolded nor reduced. All that is required for soundness is that their return type is inhabited", and "they may appear in propositions and proofs; their equational theory in Lean's logic is simply very weak" ([Lean reference, Recursive Definitions](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/)). Lean writes the word `partial`; Curios reads the verdict off the body.

## Rejected

- **A fix for each finding.** Those left make the older rules accept more, a case at a time, on the ground that the value rule answers for the case. That ground covers every case.
- **The rule beside a recursion in a block**, were the language to be given one again. Step 3 would then need a constant that chooses a value of any type that has one, and Curios refutes a function that decides every type, so choice cannot be borrowed from Lean's logic unargued.
- **Keeping type totality alone.** The knot it was written for, `let Bad: Type = Sink(Bad)`, is folded: a value of `Sink(Bad)` is never one of `Bad`.
- **A lint for a type that is its own loop.** The evaluation cycle refuses it in words the language has.

## Open

Whether evidence for a loop is a value or a proof that one exists is [soundness/103](103-a-loop-is-accepted-where-its-own-text-shows-a-value.md)'s. It lands after this, and step 2 rests on a value.

## Stages

1. **A test of descent reads descent.** 135 tests of `curios/src/tests/rules/` see that a recursion does not descend by a refusal this rule removes, and see that its control does by the control's being accepted, which would then show nothing. `Control::loops` states both: the recursion descends in the control and not once edited, by the verdict the elaborator records of it and by the one the certifier files, which are found apart, nothing in the text saying it. *Check:* each converted test passes with its old patterns still beside the new line, and then without them. 123 convert at once, and 12 whose recursion answers a type convert in stage 2. They were counted before the tests that wrote a recursion in a block were respelled, so the count is taken again as the stage opens. Test code alone, and waits for nothing. The refusals are named as well in ten files of `curios-cert/src/recheck/`, in `infer/tests/declaration.rs`, in `graded.rs` and `recorded.rs` under `calls/tests/`, in `equation.rs`, `group.rs` and `inversion.rs` beside those fifteen, and in tests of `curios-elab`, `curios-pipeline` and `xboard`: most test the two rules and leave with them, in stage 2.
2. **Both checkers ask the one rule**, in one change with the documents it makes false. *Waits for* a whole hunt of two [charters](000-charters.md) over the rule as built, with no route to `False`: *a type may be shown a value no term of it is*, with `read_off` named, and *a loop's value put in its place may break a descent shown without it*, which for a declaration asks a recursion that stands before the loop, to be named in its type, and after it, to call it. *Check:*
   - the eight programs and every control answer as the rule says, those that print run to the end;
   - the forged knot through one loop's own type is refused, and accepted with the last clause taken out in a scratch build, which shows that the clause is what refuses it;
   - no witness of the board is accepted; the witnesses that name `NotTotal` or `PartialInErasedPosition` name the refusal that takes their place;
   - `/std` is accepted whole, with each member assumed after its own signature, which settles whether a type left open in a signature and solved from a body can name a later one;
   - `let b: True = b`, `let T: Type = T` and the same through two declarations are refused as an evaluation cycle.

**Any witness accepted at `False` ends it.**

## Verification and retirement

The six findings, and the one on the decision's sentence, left the queue when this was filed. The last two were a specification's of their own, which moved four checks out of the elaborator, two of them the two rules this one removes; it was retired into this one on 2026-12-25, by the user's word. The documents stage 2 restates: Totality of the erased program; [Only a declaration recurses](../../design/surface/only-a-declaration-recurses.md), which gains that this rule rests on it; the decision on `Prop`, for the closed match; `curios-cert/README.md` and `curios-elab/README.md`; the decisions on the independent certifier, on conversion and on the soundness board, where each names one of the two rules; [tooling/103](../tooling/103-a-refusal-that-rests-on-a-definition-not-known-to-terminate-gives-one-account-of-it.md), whose first report leaves; [arithmetic/200](../arithmetic/200-an-arm-is-handed-the-index-equations-no-variable-solves.md), where it rests on proof totality: its point on an index not known to end, which holds its third stage, is settled by this rule, a proof being free to name such an index.

What rests on "every proof is total" and is written again with it: the head of `curios-analysis/src/totality.rs`, which gives it as the premise for descending through a proof's payload, where the reason becomes that the value put in is total; the comment of `curios-analysis/src/weak_head.rs` on the match that fires closed; `curios-erase/src/eraser/function.rs`, on a `let` that is not computed; the list of `curios-cert/src/tests/shared.rs`, which holds both functions that go; and the comments of `curios-cert/src/recheck/registry_tests.rs` on irrelevance.
