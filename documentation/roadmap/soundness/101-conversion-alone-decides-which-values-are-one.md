# Conversion alone decides which values are one

This breaks today: conversion is not transitive, and whether two values are one can depend on whether each stands alone or in a sum. [The carriers' algebra stays in conversion](../../design/arithmetic/the-carriers-algebra-stays-in-conversion.md) needs conversion "symmetric, transitive and closed under substitution", and [A term is one where conversion says so](../../design/arithmetic/a-term-is-one-where-conversion-says-so.md) has the two checkers agree "only where conversion is transitive". There are two causes: some values are matched with their levels and sorts left out, and two calls of different definitions are never put to conversion. No closed term at `False` is known from either.

**Its next step is stage 1, a delivery nothing holds back.** Stage 2 begins with a design, put to the user before any of it is built.

## What is wrong today

Each answer below was taken at `de57b319a`, beside controls that answered as they should.

- **Values are matched with their levels and sorts left out.** Four places do it, at a carrier that holds no type: a number, a truth value, a byte, a float or a packed sequence.
  - `same_atom`, and the key `Atoms::handle` files an atom under (`curios-core/src/atoms.rs`).
  - `agree`, which holds one operation to another (`curios-analysis/src/classify.rs`).
  - `one_up_to_instances`, in the same file. Where the heads of two calls differ in their instances alone (`apart_in_instance`), it compares their arguments and nothing else. A classing asks it of two atoms (`Classes::join`), at these carriers alone, and so does each checker's `asked_scrutinee` of a stuck call beside an equation's scrutinee. Where the value may hold a type, the certifier compares the two calls whole, and the elaborator joins their instances once the arguments agree.
  - `unread`, in the same file, which keys an operation with an operand the table leaves out, a quotient or a remainder, by the operands it does read.

- **The argument for it covers levels alone, and not conversion.** [Case equations and their key](../../design/soundness/case-equations-and-their-key.md) rests it on Core having "no elimination from a type or a level into such a value". That says nothing of a sort, and one value at every level would still leave conversion to say so. `Term::erased_universes` drops both the levels and the sorts of an instance.

- **The certifier accepts each step of a chain and refuses its ends.** Asked in Curios/Core by `refl`, over `x: Nat`:
  - *Sorts.* Take `tt(A: Sort, x: A, y: A) -> A => x`, `ff` as its `y`, `says(p) => Eq()(p, tt)` and any `g: (Prop) -> Nat`. The chain is `g(says(tt)) + x` at `Type`, the same at `Prop`, `g(says(ff)) + x` at `Prop`, and the same at `Type`. At `Prop` the middle two are one rightly, since `tt` and `ff` are proofs there. All three steps are accepted and the ends are refused, as the first step is at `x = 0`.
  - *Levels.* Take `Univ: Type 2 => Type u`, where `u <= 1`, and any `g: (Type 2) -> Nat`. The chain is `g(Univ) + x` at level 0, the same at level 1, and `g(Type 1) + x`. Both steps are accepted and the ends are refused, as the first step is at `x = 0`.
  - *What follows.* Through `Nat/le/antisym`, it accepts a proof of `((X: Prop) -> Dec(X)) -> False`, where `Dec` is a decision kept as data, and a proof that every `g` gives `Type 0` and `Type 1` one number. `refl` proves neither equality alone.
  - *Why no `False` is known.* Evaluating a closed term reads no level and no sort its names are used at, so both spellings give one number. That is an argument from reading the certifier's reductions, its closed evaluation and its check of a declaration's sort, and no proof. The elaborator was read in part and not asked, and whether an ordinary program reaches this cause is not known.

- **Two calls of different definitions are never compared.** A classing lists the pairs it puts to conversion by a key (`Pairing`, `curios-analysis/src/classify.rs`), and a call's key is its head and its number of arguments. `Beside::Others` leaves out every call with another key, so such a pair stays two atoms. The documentation calls this "a cost filter failing toward refusal", which is an answer of no that conversion never gave. The elaborator accepts the first of these by `Eq/refl()` and refuses the second, with no level and no sort in sight:

  ```curios
  let small(n: Nat) -> Bool => match n | 0 => true | _ + 1 => false end;
  let tiny(n: Nat) -> Bool => match n | 0 => true | _ + 1 => false end;

  Eq()(small(x + y), tiny(y + x))
  Eq()(small(x + y) || small(z + w), tiny(y + x) || tiny(w + z))
  ```

  It answers the same of a definition that only calls `small`, and of a sum of calls to two such functions into `Nat`. The certifier shares the classification and was not asked on its own.

- **Tests state both rules.** The first is stated by `an_atom_of_a_carrier_that_holds_no_type_is_one_up_to_universe_instances`, `one_operation_at_two_universe_instances_is_one_number` (one in each checker), `two_calls_apart_in_a_universe_instance_are_asked_about_by_their_arguments`, `every_law_holds_over_calls_apart_in_a_universe_instance` and `INSTANCES_HELD` (`curios/src/tests/laws/written.rs`), and the second by `two_calls_of_one_head_may_be_one_and_two_heads_may_not` and `a_judge_is_asked_only_about_pairs_that_may_be_one`. By its tests' names and descriptions, the law suite that reverses, chains and substitutes (`curios/src/tests/laws/audit.rs`) has no two values that differ in their sort alone, no chain through an atom's identity, and no literal that leaves a value alone.

## What a prototype showed

A throwaway prototype over `de57b319a` made three changes: `same_atom`, `Atoms::handle` and `agree` compared terms as written, a call of any head was put beside any other, and the elaborator, while classing, joined the levels and sorts of two atoms that differed in nothing else.

- **Both checkers accept the library**, `/sys`'s 247 items and `/std`'s 3,311. `/sys`'s images are the same bytes and `/std`'s are not. Which of its declarations moved was not looked at.
- **Each case above has one answer**, alone, in a sum and at `x = 0` wherever it was asked so, and each chain's steps agree with its ends. The two proofs at `Prop` are still one.
- **The first cause is not fixed without the second.** With the first change alone, the elaborator refuses three theorems of `curios-prelude-build/std/Set/has.crs`. They compare a call of `has` with a call of `is_some`, and it accepts them once the two are put to conversion.
- **One theorem still needs its levels joined**, `_an_intersection_and_a_difference_share_no_element` (`curios-prelude-build/std/Set/tests.crs`). Three of the pairs it puts to conversion differ in levels and sorts alone, and hold no other unknown.
- **It is no design.** The joining is one that [A question reduction asks is answered by plain reduction](../../design/soundness/a-question-reduction-asks-is-answered-by-plain-reduction.md) rejects: where a call is commuted or repeated, "the levels close apart, so the certifier refuses what the elaborator accepted". A library that both checkers accept does not answer that.
- **It left two of the four places as they are**, `one_up_to_instances` and `unread`. No case above has two calls whose heads differ in their instances, so whether `/std` stands without those two is not known. The comparisons the wider list adds were not counted, and the suites of the laws, of respelling and of universes were not run.

## Decided

- **Conversion alone decides whether two values that hold no type are one**, as it does for any other value. If that refuses what ought to hold, the fix is where levels are chosen or where conversion compares, and never an exception for folds. A program, a test or a decision that relies on the old rule is restated, and is no reason to keep it.
- **A pair is passed over only where conversion would answer no.** A filter that passes over any other pair gives an answer of its own.
- **The trusted base is never handed a term with its levels and sorts removed.** It gets a hash of one, which can find a candidate and, being no term, cannot be compared as one, so using it as an answer does not compile.

## Open

- **How the elaborator makes two open instances one.** This is stage 2's design. Each written call takes levels of its own, which stay open until its declaration closes, so conversion that commits nothing holds two such calls apart. Joining them while classing is what the prototype did and the decision rejects, so its reason is tried first, over a commuted call and a repeated one, in both checkers. A pair that is joined and then not needed, or that could have been paired another way, must not leave a verdict to the order it was met in. The other two places to look are where the levels of a written call are chosen, and the comparison of the operands that are left once the rest are paired.
- **What a question reduction asks may do.** It commits nothing, so two calls of a recursive definition at two open instances may meet no equation beyond the exact key. Whether `asked_scrutinee` needs a rule of its own follows from the design above, and it should be one rule for every carrier.
- **What the wider list costs.** Every call may then be compared with every other. The comparisons are counted before and after, on `/std` and on the growth suite's programs, and a filter that brings the count down has to keep the second decision.
- **What orders an atom.** `Atoms::handle` ranks an atom by the term it is known by, and `magnitude.rs` (`curios-core/src/reduce/intrinsic/`) ranks a factor with its instances left out. Each order has to agree with the identity beside it, and must not move when a level is solved.
- **Where the elaborator keeps its own projection.** It files case equations and reducts under terms with their levels and sorts removed. It then holds the two terms of a case equation at one instance, and takes a reduct only where its key, carried to the new levels and sorts, is exactly the term it was asked for. `Term::erased_universes` keeps its result on the node, in `curios-core`, so the move either finds that memo another place or pays for it.

## Stages

1. **Any two calls can reach conversion.** A call's key no longer holds its head. Each pair that `Pairing` still passes over is argued, case by case, to be one that conversion answers no of, or is put to it: two calls with different numbers of arguments, operations of two kinds, and an operation beside anything else. Its check is the cases above and their controls in both checkers, the two tests restated, and the comparisons counted.
2. **Conversion alone decides, and the trusted base can do nothing else.** The design comes first. Then the four places go together, in both checkers, with the projection taken out of `curios-core` and a hash left in its place. Its check is both chains in both checkers, each step and the ends, alone, in a sum and at `x = 0`, and the same of two calls whose heads differ in their instances, commuted and repeated. Two such calls are also asked with arguments of two types, one a lambda, a tuple or a struct literal and the other a proof: `one_up_to_instances` puts the arguments of two calls to conversion whatever their types, and conversion's `own_type` (`curios-cert/src/certifier/convert.rs`) holds a literal to the former of the other side's type alone, so at a proposition the two would be one by irrelevance. Both checkers accept `/std`, each declaration that moves is named and argued, and the tests above that state the rule are restated. A use of a term without its levels and sorts in `curios-cert` or `curios-analysis` is shown not to compile.
3. **Every other comparison is read.** This covers the trusted base and the stages below Core. For each comparison, hand-written equality, key, rank, hash and filter that chooses what is compared, the reading says what it leaves out, who reads its answer, and why that is right. A search by name over five of the trusted crates (`curios-core`, `curios-cert`, `curios-analysis`, `curios-algebra` and `curios-num`) found 23 comparison functions and about 20 hand-written `PartialEq`s, of which only some have been read. Such a search is where the list starts and not the whole of it. Whatever it finds is filed, and a proof of `False` is an open ticket before its fix.
4. **The relation is tested as a whole**, in the law suite, which makes its rows from the law table, reverses and chains them, and asks each checker by itself (`curios/src/tests/laws/`). It gains rows whose values differ in a level, a sort, a definition or a spelling. In both checkers, each row is held to symmetry, transitivity and substitution, and each pair to one answer, alone and in an operation. Each of the four places, and the filter, is put back as a mutant that these tests have to catch.

## Verification and retirement

Each stage's check holds. The specification is retired with these restated: the atoms, the classing and its filter in [A term is one where conversion says so](../../design/arithmetic/a-term-is-one-where-conversion-says-so.md); what past the readers and the atoms of [Case equations and their key](../../design/soundness/case-equations-and-their-key.md) say of instances; the two calls apart in an instance, and the rejection stage 2 has to answer, in [A question reduction asks is answered by plain reduction](../../design/soundness/a-question-reduction-asks-is-answered-by-plain-reduction.md); and the documentation of `curios-core/src/atoms.rs` and `curios-analysis/src/classify.rs`.
