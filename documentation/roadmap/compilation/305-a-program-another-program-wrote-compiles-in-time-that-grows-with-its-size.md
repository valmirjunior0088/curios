# A program another program wrote compiles in time that grows with its size

A Curios program written by another program, from a schema, a table or a proof search, may nest thousands deep or run thousands of lines. Compiling it should take time that grows with its size. At several shapes it grows as the square of the size or faster, most of them far past what anyone writes by hand, and none known to be met by a program someone wrote.

**Not refined yet.** It waits on a consumer: a generator somebody uses whose program meets one of the shapes below. That program says which costs matter, and each is shown again on it before its fix is designed. A cost that a program written by hand is found to pay leaves this specification for [compilation's findings](000-findings.md), or for a specification numbered from `100`.

The rule is already decided for our own stages: [every stage but reduction costs the graph it is handed](../../design/compilation/every-stage-but-reduction-costs-the-graph-it-is-handed.md). The code generators are held to nothing, and only what we emit for them is ours to change.

## What is known

Each growth was read when its cost was filed, at the sizes given, and is not retaken here. "By reading" marks a cause no probe has shown.

### Reading the program

- **Modules nested n deep**: near the square of n, from 1,250 to 5,000 levels, in time and in memory. By samples, a module's name is as long as its depth, and is hashed and compared whole at every lookup (`Spelling`, `Qualifier::cmp`, `curios-common/src/qualifier.rs`). Fix, not drawn: a name compared by its interned parent and its last segment.
- **A tuple pattern a `let` takes apart, nested n deep**: the square of n in what is counted, at 600 and 1,200 levels, where the same pattern in a `match` arm is linear. By reading, each level closes a `let` block of its own over everything beneath it (`wrap`, `curios-module/src/into_core/lowerer.rs`). Fix: one capture for all the levels.

### Elaborating it

- **A term whose type nests as deep as the term does**, `Option/some(Option/some(…))`: five to seven times a doubling, at 120 to 480 levels, and about the square in erasure. Each level's implicit argument is checked whole again, since the table that would answer is dropped with the search it was filled in (`solved`, `curios-elab/src/convert.rs`). Fix: its entries that name no local and no open part are kept until the declaration ends.
- **A nested list literal whose type an implicit argument is solved to**: near the square, at 400 to 1,600 levels. By reading, checking an argument builds equal terms anew, and a later table compares them whole. Fix: a check that changes nothing hands back the node it was given.
- **A numeral at the centre of nested generic calls**: three to four times as long for each level added, at 11 to 13 levels. By reading, the cache refuses a term that holds an open universe level, and the numeral waits for the end of its term. `curios-elab/README.md` says that nothing it caches by costs work per occurrence of a shared node, which is false of this one.
- **Two variables of a nested record compared**: the square of the depth at 500 and 1,000, and the cube for a call on a curried chain or a path of fields. A path that can unfold nothing is walked to its root at each step (`unfold_rec_proj`, `unfold_rec_apply`, `curios-analysis/src/reduction.rs`), which both checkers trust. Fix, not tried: a path that names no declaration is answered at once.
- **A tuple pattern nested under a `let` or a parameter**: past linear in elaboration, and every nested pattern past it in the certifier. Neither cause is known.
- **A list literal of k locals taken apart**: the square of k, 2.5 s at 512 and 8.0 s at 1,024 over ten declarations. Each rest asks again what every local reduces to. Fix: the scope is asked once a literal.
- **A sum denoted from its syntax**, as a proof by reflection does: the square of its leaves, at 100 to 400. The cause is not known.
- **Many guards in view at once**: the elaborator's time grows four to five times a doubling, at 40 to 160 guards, and no look counts it. By reading, a stuck form is put to every equation in force, and each height checks again what the last one read (`kept_spelling`, `curios-elab/src/reduce.rs`).
- **Many facts in scope**: the prover reads every fact for each bound, so a declaration pays its bounds times its facts; at 64 of each that is two thirds of elaboration's looks. Fix: the scope's statements are read once.
- **A recursion whose local functions each apply the one before twice**: twice the work for each function. `let f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => let a0 = (x: Nat) => f(k) + x; let a1 = (x: Nat) => a0(a0(x)); … aN(k) end;` takes `check` 1.7, 5.1 and 18.9 billion instructions at N of 10, 12 and 14, and 0.5 at each where `a0` answers `k + x`, which names no recursion. By reading, the walk that counts a recursion's calls opens a local function again at each application (`Walk::walk_redex`, `curios-analysis/src/totality.rs`), though it counted the function's calls where its `let` binds it. Fix: where the function was walked at its `let`, walk the arguments alone. By reading it moves no verdict, since what opening adds is the same calls, graded closer.
- **Type functions that each name the one before twice under a `match`**: twice the universe levels at each link, 26, 82 and 282 at 4, 6 and 8. Whether two mentions may share their levels is open.

### Certifying it

- **A body of n `let`s**: the square of n, at 2,000 to 8,000, 2.6 s at the last, and no look counts it. Each binder is asked whether it holds a proof with every earlier binder assumed again (`Asking::proves`, `curios-cert/src/certifier/stating.rs`). Fix, in the trusted base: only the binders its type names are assumed.
- **A recursion of m declarations, one of them edited**: the check after the edit costs more than one from nothing. Over `pub let f0(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => f1(k) + 0 end;` and its like, each calling the next and the last the first, a package's `check` takes 4.3, 13.9 and 57.3 billion instructions at 100, 200 and 400 after one numeral is changed, and 4.1, 8.9 and 30.1 from nothing; the same declarations each calling itself take 0.6, 0.7 and 1.0 after the edit. Seen on 2026-12-25 with the compiler built from `40193873b`. At 400 certifying the recursion takes 6.3 s where from nothing it takes 1.0, and elaborating it 1.5 s more. By reading, a member's body is digested as its whole recursion (`Readable::digest`), and `Adopting::judged` asks that of each member, of the baseline and of the walk (`curios-cert/src/baseline.rs`), so m members cost 2m digests of all m. Fix, not tried: the recursion's digest is taken once, and a member's is that with its index.
- **A call handed its arguments one list at a time, `g(a)(a)…`, where a `let` binds `a`**: near the square of n. At 5,000 its declaration takes 10.8 s to certify, and 1.5 s where `a` is a parameter and nothing is bound. Each call asks whether its head names a declaration by putting every `let` in scope through the whole of it, every call before it included, and reads its outermost form alone (`certifier.graded(&apply.head)`, `infer_within`, `curios-cert/src/certifier/infer.rs`). Fix, in the trusted base: a head written as a call or a field is read as it stands, and only a name is looked up.

### Generating its code

- **A nested list literal**: Binaryen and Cranelift take near the square of the depth, at 2,000 to 8,000 levels. Which pass is not known.
- **A sum of several hundred products**: Binaryen's time grows 2.65 and then 2.85 times a doubling, at 100 to 400 terms, nearly all in its inlining pass.
- **Many string constants**: Cranelift takes three and a half times as long at 10,000 as at 5,000, where the same count of numbers takes twice as long. Neither the list that holds them nor their data segments are the cause.
- **A literal whose elements are the answers of calls**: by reading alone, each answer is held in a local until the whole literal is built, so past 50,000 elements an engine refuses the function. Fix: the array is begun before the first call.
- **Many functions over many types**: numbering a module looks for each function's type among all of them (`Indices::new`, `curios-wasm/src/writer/indices.rs`), so it costs functions times types, 172,755 steps at most in the corpus. By reading alone. Fix: the walk that numbers the types keeps each by its name.

## Open

- What a generator would meet first, which sets the order.
- Whether the shared causes reach further than shown: a check that hands back its node may also settle part of the nested-type cost and the nested patterns. The search for a witness over a nested type is a second program for it, seen on 2026-12-25 with the compiler built from `02c33e1d2`: under a witness for `S(A)` from the one for `A`, `Deep/depth(@S(S(..Z)))` written out takes `check` 3.5, 17.9 and 116.9 billion instructions at 125, 250 and 500 levels and is killed past 3 GB at 2,000, where the same types handed to a function of `(@A: Type)` take 0.6, 0.6 and 0.8. By reading, each level's `@A` is solved to a type that a check rebuilds whole, and keeps (`solved`, `curios-elab/src/convert.rs`); where a function computes the type, `up(500)`, each level's solution is a call, and 125, 250 and 500 levels take 0.8, 1.1 and 1.8.
- What counts the work of the stages past erasure, which is [tooling/300](../tooling/300-parsing-and-the-stages-past-erasure-count-their-work.md)'s to settle.

## Verification and retirement

The consumer's program is compiled at three sizes, each double the last, and every stage of ours takes about twice as long at each doubling. `growth_slopes` states no growth past its slope for a cost held here, and the nesting suite (`curios/src/tests/nesting.rs`) compiles at its full depth each shape it now takes at less because of one. Both name this specification until then.
