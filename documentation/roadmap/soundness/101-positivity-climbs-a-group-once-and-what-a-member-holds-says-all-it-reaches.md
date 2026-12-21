# Positivity climbs a group once, and what a member holds says all it reaches

**A bug.** `curios-analysis` takes three least fixpoints over a recursive group's unfolding, variance's and positivity's two, and only variance's keeps every climb in progress; and what positivity's walk of the records keeps of a member is a summary of the member's own parameters. So a record that holds itself through a recursion written inside it is accepted, by a name from around the recursion or by the order two records are walked in, where [the decision](../../design/theory/strict-positivity-modulo-polarity.md) refuses it; and a structure over two local recursions that reach each other takes all the memory there is, in a valid program. Both checkers share the walks.

**Its next step is a delivery**: stage 1.

## What is wrong today

The first three are checked on standard input by `run -` with the compiler built from `e6e5e1afb`.

- **A record that holds itself through a parameter around a local recursion is accepted.** Over `struct S(X: Type, n: Nat): pub Type { f: (() => let R(k: Nat) -> Type => match k | 0 => X | j + 1 => {Nat, R(j)} end; R(n))(), }`, the declaration `struct T: pub Type { s: S(T, 3) }` is accepted and the program prints. Control: with `R` at the top level, handed `X`, it is refused, "holds itself", "`T` reaches itself through record fields and function results alone".
- **A record that holds itself through a recursion another record of its group wrote too is accepted, and refused under another name.** `struct A: pub Type { n: Nat, f: (() => let R(k: Nat) -> Type => match k | 0 => B | j + 1 => R(j) end; R(n))(), } and B: pub Type { n: Nat, back: Option(A), g: … }`, `g` written as `f` is, is accepted, `B` holding itself through `g`. Control: with `A` written `Z` it is refused, "holds itself", "`B` reaches itself through record fields and function results alone", "through its field `g`".
- **A structure over two local recursions that reach each other takes memory without bound, in a valid program.** Over `let Outer(X: Type, n: Nat) -> Type => match n | 0 => X | m + 1 => (() => let Inner(k: Nat) -> Type => match k | 0 => Outer(X, m) | j + 1 => {Nat, Inner(j)} end; {Nat, Inner(m)})() end;`, the declaration `struct Held(X: Type): pub Type { n: Nat, f: Outer(X, n) }` is refused, "budget spent", holding 205 MB at `--budget 100000`, 401 MB at 200,000 and 1,111 MB at 400,000, so the default of 30,000,000 is never reached. Controls, each accepted near 149 MB: `Inner` answering `X` at `0` with `Outer(X, m)` named beside it, so that both recurse and neither goes back to the other; and `Outer` named by a function's parameter and by no structure.
- **The checkers do not end on a record so held**, seen at `e6822ba8b`: over the first program `let F(x: T) -> Type => F(x.s.f.1)` spends its whole budget where it is declared, and with `R` answering `R(j)` alone past nought, `Eq()(t, u)` at two variables of `T` is refused for a budget of 10,000 after 1.4 seconds and of 30,000 after 17.7. No way to a false proof was found, and none is expected: `T` is strictly positive and has no value, which is an argument and not a check.
- **A chain pays for the same cause with no way back**, seen at `2b3d0a3bf`: of type functions `Fi(X, n)` that each answer `F(i-1)` in both arms of a `match`, beside their own call, a structure over the eighth is checked at 626 MB and over the tenth is stopped past 3 GB; where each calls the first instead, fourteen take 112 MB.
- **Each constructor whose payload reaches a large closure pays that closure again, in each checker**, seen at `e4d036db7` with `--profile` under `check -`, over the runaways fixture (`curios/src/tests/runaways.rs`) grown to N constructors each holding `@fits: Holds(_fits(s))`: the run's looks are 455,164, 840,520, 1,611,256 and 3,152,728 at 8, 16, 32 and 64 constructors, where the same 64 holding `Holds(true)` read 57,042.

## What is known

- **Three fixpoints, one bookkeeping.** Variance's `Climbs` (`curios-analysis/src/variance.rs`) holds every climb in progress, outermost first, each with its estimate, and keeps a result past its climb only where the climb read no estimate from around it; `2d608d7ba` closed the same gap with it. Positivity's `Walk::summary` and `summarize` (`curios-analysis/src/positivity.rs`) hold one estimate, the group's being summarized, each step a walk of its own with no summary in it; and `Holding::member_holds` holds one, `estimating`, which it takes away while an inner group climbs.
- **So an inner group whose body leads back climbs the outer one again from nothing.** `Outer`'s summary meets `Inner`, whose own climb lets `Outer`'s estimate go, and `Inner`, closing over `Outer`'s parameters, is a new group each turn. Where nothing leads back, every step of a climb still reads the groups below it anew, the chain's cost.
- **A structure's held set is kept for the pass whatever its walk read.** `Holding::held` files it even where the walk read a climb's estimate through `member_holds`, and `members` keeps a group's summary under the group alone. Two local recursions written alike are one group, `RecGroup` being equal by its members (`curios-core/src/term/shape.rs`), and structures are walked in the order of their names: so `A`'s walk climbs `R`, `B` is walked inside that climb against the estimate, and its set stands.
- **A member's summary is of its own parameters.** It is a `Vec<bool>` over the member's leading parameters; a variable bound around the group is dropped where the body meets it, and the structures the body reaches are not said. The decision states the wider reading for polarity already, "It covers what the body names besides the member's own parameters", by the same argument.
- **`reaching` and `named` are a walk's**, made empty in `Walk::over`, and `sweep` makes a walk for each part and each target of a declaration, each round of `fixpoint`. What the two answer reads the set's names, `Driver::judged` and `Driver::body` alone, none of which changes within one `positivity_vectors` call.
- **Nothing is the checker's own.** The elaborator (`curios-elab/src/positivity.rs`) and the certifier (`curios-cert/src/recheck.rs`) each call `curios-analysis` through its `Driver`, so every stage is one change in the trusted base's closure.
- **With the climbs drafted for the walk**, the chain's eighth takes 121 MB, its tenth 186 and its twelfth 479, what is left being the levels of [compilation's entry on them](../compilation/000-findings.md).

## How peers answer it

Read at each's source, its `master` on 2026-12-21.

- **Agda reads a summary filed for each definition.** The definitions of a mutual block and each of their arguments are the nodes of one occurrence graph, an argument's occurrence is the transitive one over the whole graph, and it is filed (`setArgOccurrences`, `src/full/Agda/TypeChecking/Positivity.hs`); a definition of an earlier block is read by what was filed for it and never unfolded (`defArgOccurrences`, `Positivity/OccurrenceAnalysis.hs`). Its fixpoint is one over the block, so no climb nests. [The decision](../../design/theory/strict-positivity-modulo-polarity.md) rejects the graph and the filed vector for a group closed over a walk's own binders, which has no key that outlives the walk. Its counterpart of the holding rule reads the same graph: a record that occurs in itself unguarded loses its eta and must be declared `inductive` or `coinductive`.
- **Rocq computes the unfolding and summarizes nothing.** `check_strict_positivity` (`kernel/indtypes.ml`) puts each argument's type in weak-head normal form, a fixpoint's unfolding included, so a recursive definition applied to closed arguments is read as what it reduces to, and one stuck on a variable is refused.
- **Lean's kernel takes the weak-head form and reads no further.** `check_positivity` (`src/kernel/inductive.cpp`) accepts a function type whose domain holds no occurrence, or the declared type applied; nesting is recognized before it by spelling alone, so a definition that reduces to the declared type is a recursive argument, and one that reduces to a pair holding its next call is refused.

None of the three takes a least fixpoint over a group closed over binders, so none meets a climb inside a climb. For the nested fixpoints themselves the answer is Bekić's: an inner fixpoint taken at the outer estimate, the outer then taken over it, is the joint least fixpoint, which is what `Climbs` computes.

## The design

1. **One owner of a climb.** The bookkeeping moves beside `least_fixpoint` (`curios-analysis/src/reading.rs`) as one type over a key and an estimate: the climbs in progress with their estimates, read at any depth, the results settled outside every climb, and which depth a climb read. Variance climbs through it as it does today, positivity's `Walk` with a group's summaries for its estimate, and `Holding` with a member's.
2. **A summary is kept where it rests on no estimate.** A result that read an estimate from around its climb stands for the step that read it; one that read none is settled, for the walk in `Walk` and for the call in `Holding`. A structure's held set follows the same rule.
3. **What a member holds says all it reaches.** `Holding`'s summary of a member states, beside its own parameters, each binder around it and each structure its body reaches through fields and results alone, so a structure whose walk is underway meets its way back whichever walk read the member first.
4. **What a term reaches is read once a call.** `reaching` and `named` are held for the `positivity_vectors` call and lent to each walk beside its data; `naming` stays the walk's, since whether a node names a target depends on the walk's parameters.

**Rejected.** A second bookkeeping written in `positivity.rs` for its two walks, the smaller change: one rule in three places, the gap `2d608d7ba` closed for the first having stood in the other two since. **Rejected.** One walker for the three, which the decision rejects already: they record different things at the same nodes, and what they share is a piece.

## What it does not take

- **The levels a chain of type functions carries**, twice at each link, are [compilation's entry](../compilation/000-findings.md) on them.
- **Positivity through a type former** is [theory/300](../theory/300-positivity-through-a-type-former.md).

## Stages

1. **The climbs move beside `least_fixpoint`**, variance unchanged. Check: variance's tests and the suites under `curios-analysis/tests/driven/` stand, and no image of `/std` moves.
2. **Positivity's two walks climb through them.** Check: the structure over `Outer` is accepted within a small budget, as a test through the elaborator and the certifier, with its two controls and the chain at ten; whatever the walks answer today they answer still.
3. **A held set is settled outside a climb, and a member's summary says the binders around it and the structures it reaches**, with the decision's sentence on a recursive definition's unfolding restated to say so. Check: each of the first two programs is refused, "holds itself", in both checkers, the second under either name; their controls stand; and each structure of `/std` and the corpus this refuses is named, none being expected.
4. **What a term reaches is read once a call.** Check: the fixture's looks at 8 and at 64 constructors, near its control's.

The refusals are the harm and come third, since a held set is settled outside a climb only once the climbs are kept. Stage 2 accepts what today exhausts its budget or the machine, and nothing else: nested climbs that read the outer estimate reach the joint least fixpoint the walk computes today where it ends. Stage 3 refuses more and accepts nothing, and what it refuses is what the same recursion written at the top level is refused for today, at every argument: with `R` answering `{}` at nought and `{X, R(X, j)}` past it, `struct T: pub Type { s: S(T, 0) }` is refused, "holds itself", though its values would end.

## Verification and retirement

Verified by the programs above in both checkers and by the images of `/std` standing across stages 1, 2 and 4. Retired with [the decision](../../design/theory/strict-positivity-modulo-polarity.md) stating what a member's unfolding holds.
