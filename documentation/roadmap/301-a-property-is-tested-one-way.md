# A property is tested one way

**This is a missing capability, which the project has not adopted.** A test that makes its own cases finds what nobody thought to write down, as long as it makes the kind of case that matters. The tree has many such tests, each with a way of its own to make cases, to bound them and to say what failed, and none can say which kinds of case it never made. One crate and one set of rules would give all of them small cases first, the same cases in every run, failures shrunk to a small case, and a build that fails where a kind of difference is added and no test makes it.

**Its next step is delivery, stage 1**, which waits on nothing.

## What is missing today

Read over the code of `de57b319a`. The tests were found by a search of names and of known generators, so this is no whole inventory, which stage 2 makes.

- **Four generators of cases are written by hand.** `curios-common/src/persistent/tests.rs` and `curios-algebra/src/boolean/test_support.rs` each hold a `Draws`, and `orders` in `curios/src/tests/laws.rs` holds a third, all three over the same constants. `curios-num/src/floating/tests.rs` holds a `Stream` of another kind. Some say which seed failed, and no search found one that shrinks a failing case.
- **Others run every small case**, each bounded in its own way: the reduction laws, at every closed instantiation (`curios-core/src/reduce/intrinsic/tests/laws.rs` and `nat.rs`); level entailment (`curios-analysis/src/entail/tests.rs`); the free monoids' laws (`curios-anf/src/semantics/tests.rs`); and the edge grids of `curios-num` and `curios/src/tests/numeric/grid.rs`.
- **Others hold two answers to each other**, such as a persistent map and a `HashMap` (`curios-common`), the closed machine and the strategy (`curios-cert`), and an incremental compile and a whole one (`curios-pipeline`).
- **Others change a row in a way that keeps its verdict**: the conversion laws reversed, chained, at compound terms and under each context (`curios/src/tests/laws/`).
- **Nothing says which kinds of case were never made.** The audit of the conversion laws reverses them, chains them and substitutes into them, and passes. By its tests' names and descriptions, it never puts two values apart in a sort alone, chains through whether two such values are one, or puts a literal that leaves one value alone. Cases of those kinds show conversion to be neither transitive nor closed under substitution. And one test, `two_calls_of_one_head_may_be_one_and_two_heads_may_not` (`curios-analysis/src/classify/tests.rs`), takes what the code does as its expected answer.
- **A clean run says what its generator made, and nothing more.** The audit of 2026-12-01 put 16,737 generated families to both checkers' positivity and found no disagreement, on the day two gaps in it were found by reading: its generator made no index in a constructor's target, no structure and no recursive function of types.

## Known

- **Where a shared crate can stand.** `curios-num` takes `curios-archive`, `num-bigint` and `num-traits`; `curios-algebra` takes `curios-num` alone; and `curios-common` takes `curios-archive` and `curios-unicode`, beside two external crates, and not `curios-num`. None has a dev-dependency. A crate with no dependency can be a dev-dependency of each with no cycle.
- **It adds nothing to what is trusted.** The trusted base is `curios-cert`'s closure of normal dependencies ([The trusted base is a crate boundary](../../curios-cert/README.md#the-trusted-base-is-a-crate-boundary)), which holds no dev-dependency.
- **Two reasons it meets.** `curios-algebra`'s README has it depend "directly on `curios-num` alone", a rule about what its source may reason over, which is restated as one about normal dependencies. `curios-num` writes its own generator since "what is under test is arithmetic, and a generator is not worth a crate". A crate over Rust's own integers is as independent of that arithmetic, and the second half was said of one generator.
- **Its name.** The `x` prefix marks the jig's crates, each reached by an alias and left out of the compiler's checks ([The jig's crates are members the compiler's checks leave out](../../xtask/README.md#the-jigs-crates-are-members-the-compilers-checks-leave-out)). This one is a library that the compiler's tests link and has no command. Its own tests are the compiler's to run, so it takes the other prefix, and the README says why a crate that ships nothing does.
- **What it adds.** One member to the workspace's 39, one row to its dependencies, one dev-dependency in each crate that takes it, and no third-party package. The search found tests of these kinds in eight crates: `curios-num`, `curios-algebra`, `curios-common`, `curios-core`, `curios-analysis`, `curios-cert`, `curios-elab` and `curios`. It did not count those found only by reading, as in `curios-anf` and `curios-pipeline`.
- **Peers**, each read through a search's summary alone. [SmallCheck](https://research.chalmers.se/en/publication/111867) tries every value up to a depth, and then the next. [proptest](https://proptest-rs.github.io/proptest/proptest/failure-persistence.html) saves a failing case and asks that it be committed. In [arbtest](https://docs.rs/crate/arbtest/latest) a test draws its values as it runs, and a failing seed can be minimized. Random terms [rarely type check](https://www.cs.northwestern.edu/~robby/pubs/papers/esop2015-fcphf.pdf), and making well-typed ones is [a problem of its own](https://www.cs.tufts.edu/~nr/cs257/archive/koen-claessen/icsews11astfull-24-palka.pdf).

## Decided

By the user, on 2026-12-01.

**A property is one of four kinds.**

- **Meaning**: an answer is right for actual values.
- **Agreement**: two ways of computing one thing answer alike.
- **Relation**: a change that should not move a verdict does not, as a chain, a swap, a substitution, a context or an order. For conversion and the checkers, a case is a row whose verdict is known and a change made to it, and no random term.
- **Round trip**: what is converted and converted back is what it was.

**Seven rules hold of each.**

1. **Small cases come first.** Every case up to a stated bound is run, smallest first, with each edge such as `0` always among them.
2. **Every run makes the same cases.** Past the bound, cases are drawn by the shared generator from a fixed seed. A failure names its property, its seed and its case's number, and shows the case, as Curios text where it is a program or a term.
3. **The ways two cases can differ are an enum**, such as a level, a sort, an unfolding or a proof. The test handles each in an exhaustive `match`, so it does not compile until it makes a kind that is added.
4. **A property shows that it tested something.** It states how many cases it ran and that each kind was made, and both answers where a case may have either. Beside it stand a case that must fail, and the mutant it catches.
5. **The expected answer is independent.** It is a model's, or follows from a law that the code must satisfy, and is never read off what the code answers today.
6. **A failure is kept as a test of its own**, named for what it shows and holding the case itself. A seed is not kept, since it means another case once the generator changes.
7. **An ordinary run stays the size it is.** A wider search, under other seeds or past the bound, is a step that a person starts. Anything that starts one unattended is asked of the user on its own.

**The code is the project's own crate, `curios-property`**, a leaf with no dependency, taken as a dev-dependency.

- **A test makes a case by choosing**, `choose(n)` answering a number below `n`, and the case is the list of its choices. So one piece of test code is run over every list of choices up to the bound and over lists drawn from the seed. It is run again from a list, and shrunk: the list is made shorter and its choices smaller while the property still fails.
- **The crate holds the choices, the runs, the shrinking, the report and the counts of kinds.** It names no term and no program, and holds no macro and no combinator. Each test makes its own values, and states its own kinds.

## Weighed against it

- **A library, as `arbtest` or `proptest`.** The cases are terms and programs that only the project's own code can make, and the part a library would give is small. None was shown to run every small case first. It is weighed again if a search is to follow the coverage of the code under test, or if what shrinking leaves is too large to read.
- **A module of a crate that stands.** `curios-num` is low enough to serve the others, and this has nothing to do with numbers. `curios-common` would be taken by the crates beneath it.
- **Each test's own generator**, as today. A rule about every property would then be kept by hand in each.
- **Random terms for the checkers.** Most would not type check, so most of a run would test nothing. A generator of one shape, whose every case a reference of its own judges, is another thing, and a campaign's ([A campaign holds the checkers to a reference](302-a-campaign-holds-the-checkers-to-a-reference.md)).
- **A failing seed kept in a file**, which says nothing to a reader, and names another case once the generator changes.

## Open

- How a test states its bound: the length of its choices, the number of its cases, or both. How many cases each property runs.
- How a test states the kinds and the answers it must have made, so that one it never makes fails it, and how it shows its failing case.
- How the wider step is given its seed, its bound and the properties it runs.
- Whether `curios-num`'s generator moves, or its reason for its own still holds once the crate stands.
- What shrinking costs a property whose every case compiles a program.

## Stages

1. **The crate and the rules.** `curios-property`; a design decision at the root with the kinds, the rules and what was weighed against them; a line of `.claude/rules/rust.md` that links to it; and the READMEs' restatements above. Check: its own tests hold that every case up to a bound is run, once each and in order, against a count worked out apart from it; that two runs make the same cases; that a planted bug is found and shrunk to a smallest case known beforehand; that a case run again from its choices is that case; that a kind never made, and a property that runs no case, each fail; and that a property that panics is reported as any other that fails. Each is mutation-checked. `cargo tree` shows the crate with no dependency, and the certifier's normal closure unchanged.
2. **The inventory and the seeded tests.** The tests of these kinds are found by reading each crate's tests, and the list of those to move stands here until they are moved. The four generators' tests move first, or `curios-num`'s stays with its reason restated. Check: each test that moves asserts all it did, over no fewer cases and no fewer kinds, and catches the mutant it caught before.
3. **The rest of the list**, a commit a crate. Each test is brought to the rules, with its missing kinds added. Check: as stage 2's; a test that takes today's answer as its expected one has an independent answer instead; and what a move finds wrong in the code is filed as any finding is.
4. **The wider search**, a step that a person starts, as *Open* settles it. Check: one run of it finds a planted bug that the ordinary cases miss, and reports it as rule 2 has a failure reported.

## Verification and retirement

Every test the inventory lists is under the rules or has its reason to stand apart beside it. No case of a property is drawn by a generator of its own, unless its reason says so. The suite's count of tests and each property's count of cases are no smaller than they were. The specification is retired with the decision, the test rule and `curios-property`'s README stating what each owns.
