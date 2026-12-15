# A bound's proof is short, and cites laws of the elaborator's own

**What breaks today.** A bound proved from eight facts takes a quarter of a second to check, and one from sixteen a second: the elaborator writes every algebraic step of the proof as a law applied, and both checkers read each. `/std` pays it everywhere. Elaborated whole under the profiler, proving its omitted bounds is 81 s of 293 s, and 58 s of that is checking the proofs the prover wrote. The laws those proofs cite stand in the library as four public concepts, `Semiring`, `Ring`, `OrderedSemiring` and `OrderedRing`, that the compiler alone is written over. Instead the proofs are short, and the laws they cite are the elaborator's own: each proved once in Curios, in a private module of `/std`, named by the registry and checked as the library is built. The search stays as it is and the trusted base gains nothing, since the certifier types and computes a proof as any other term.

**It is the next specification taken, before any other of any area**, decided by the user on 2026-12-15: the proofs the prover writes are nearly all of the library's largest terms, the largest of which grew by half from 11 to 15 December, and the tests that print the library need gigabytes for them. Nothing it needs is open.

**Its next step is refinement**: the first question under *Open* settled, by the reading it names. It comes before [The ring's equations and the theory leave the trusted base](104-the-rings-equations-and-the-theory-leave-the-trusted-base.md), which has the elaborator write a proof at every site conversion answers by a law today, and whose identities are proved as this settles.

## What is wrong today

- **A proof's cost outgrows its facts**, by 3.9 times from eight to sixteen. The looks of the elaborator and of the certifier, per proof, over 20 copies of a chain less the program without them, at `4c727506a`:

  | Facts | Elaborator | Certifier |
  | --- | --- | --- |
  | 2 | 182,000 | 113,000 |
  | 4 | 414,000 | 254,000 |
  | 8 | 1,231,000 | 740,000 |
  | 16 | 4,856,000 | 2,834,000 |

- **The closing equation is the cause.** The facts are summed by `le_scale` and `le_add`, and the sum is carried to the goal by an equation between two differences at `Int` (`closed`, `curios-elab/src/entailment/proof.rs`). `identity.rs` proves it by spelling each atom `+1 * x + +0`, three laws an atom, and inserting each into a sorted sum, each step stated under the rest of the sum.

- **The library's build is mostly such proofs to the certifier.** The elaborator checks a proof the prover wrote 1,303 times over `/std` and its tests, 723 of them past 10 ms, and the 410 declarations that hold one take 91 s of the certifier's 122 s, what else they hold counted. Elaborating the library takes 1,012,504,608 looks and certifying it 478,020,090, counts that repeat (`cargo xbench sit prelude_build_measurements`, at `4c727506a`).

- **A proof from one fact is dear where a statement holds it.** `m / d` asks that `d != 0`, and where what is in scope is `0 < d` the prover writes the proof at each division, so every statement over one holds it again. At the commit that takes the order out of conversion, the elaborated text of one definition that proves `Int/of_nat(m) == Int/of_nat(m / d) * Int/of_nat(d) + Int/of_nat(m % d)` from `Nat/DivMod/of(m, d)` is 84,000 lines handed `0 < d` and 13,000 handed `d != 0` (`curios wonder --stage core-elab`).

- **One fact brought into scope multiplies what a declaration holds.** With the compiler built from `6116ea183`, `/std/Vec/set` prints 10,244,302 bytes at `curios wonder --stage core-elab`, `Eq/trans` on 1,428 of its lines, where the compiler released as 0.17.1 on 2026-12-04 prints 2,561: its body gained one line between the two, `let kept = List/set/length(v.list, i, x);`, a fact the prover then closes a bound from. `/std/Nat/Scale/unique` prints 4,673,568 bytes against 43,715. `/std/Vec/rest` prints 1,442 under both.

- **The library's printed Curios/Core is such proofs and little else, and they grow.** With the compiler built from `main` on 2026-12-15, 2,619 declarations of `/std`, the `let`s and `and`s of every file but its tests, print 655,855,614 characters, and 643,798,640 of them, 98.2%, are proofs the prover wrote, standing in 318 of the declarations. Without them 12,056,974 are left, and the largest declaration is `/std/Map/internal/Node/mapped_in` at 385,985, where 107 are past a million with them. `/std/Str/search/found_at` prints 39,850,048 bytes in 332,151 lines, where it printed 25,426,772 in 222,469 at `2af844f0c`, and 17,531 of its characters are outside the proofs the prover wrote, read as the widest applications of a law of equality or of the order that cite a witness of the four concepts below, an author's own step over such a proof counted with it. Of `/std/Vec/set`'s 10,244,296 characters 34,618 are outside them and of `/std/Nat/Scale/unique`'s 7,004,216, 17,801; `/std/Vec/rest` and `/std/Bool/not` hold none.

- **The library's printed Curios/Core is three times its images, and the tests that print it whole need gigabytes.** At `2af844f0c`, `curios wonder --stage core-elab --name` over each of `/std`'s 3,091 top-level declarations prints 317,664,028 bytes, where the prelude's build stores `std.pack` in 103,749,442; `/std/Str/search/found_at` alone prints 25,426,772 bytes in 222,469 lines, 2,032,636 of the bytes past the indentation: the prover's sums and the `Eq/trans` chains of the moves that close them, nested as deep as a chain is long and each shared side written out at every use. Of `/std/Vec/set`'s text above, 9,209,120 bytes are indentation and 3,742 of its 99,668 lines distinct, so nine tenths of such a text is its nesting and under a twentieth of its lines say anything new. The five tests of `curios-prelude` that print the library whole (`tests::every_unit_of_the_prelude_is_written_as_curios_format_writes_it` and the four `tests::every_unit_of_the_prelude_reads_back_*`) pay for it in memory and time: read each alone on 2026-12-14 on a branch over `8c692bedc`, by the kernel's high-water mark of the process sampled every second, the format test peaks at 10.2 GB, the two that read the whole spelling back from its text and its tree at 5.6 and 4.4, and the two under the spelling that names every node met again (`Spelling::with_sharing`) at 1.7 and 1.3, those two taking three fifths of the time the two under the whole spelling take, so the first three side by side can end a run of the suite under a 24G limit, as they did twice at `d4602792f` and did not at `ce497ad84`, and each runs to its end alone. Each test's time is its passes over that text, the printing of it and the reading of it back.

- **Four concepts of `/std` are the prover's vocabulary.** They hold 28 laws. The registry names 25 for the prover; the library cites three outside the proofs of `Int`'s own operations, `add_zero_l`, `sub_cancel` and `le_scale`; nothing cites `le_add_mono_l` or `lt_add_mono_l` through it; and no declaration of the library or of `programs/` is written over any of the four, whose only witnesses are `Nat`'s and `Int`'s. They are concepts so that the compiler names an interface and no theorem, which put what serves the compiler alone in front of every reader of the library.

- **The compiler states the algebra in Rust a second time.** `identity.rs` is 966 lines of code that `proof.rs` alone reads, to write the steps the laws it cites take.

## What was read

- **How a proof is written decides its cost.** The looks of the elaborator and of the certifier, per proof of a chain, read as above:

  | Written as | 8 facts | 16 facts |
  | --- | --- | --- |
  | steps at `Int`, as today | 1,231,000 and 740,000 | 4,856,000 and 2,834,000 |
  | steps at `Nat`, the sum cancelled by a law | 2,798,000 and 709,000 | not read |
  | the facts summed by steps, the closing equation by a theorem assumed | 587,000 and 200,000 | not read |
  | one certificate, checked by a theorem | 544,000 and 365,000 | 1,384,000 and 899,000 |
  | the same, the theorem cited by its path | 379,000 and 345,000 | 957,000 and 857,000 |

- **A theorem that checks a certificate is proved in Curios**, in about 160 lines both checkers accept in about a second, with the order in conversion and with it gone. `Poly` is an atom's place, a literal, a sum, a difference or a product; `denote` reads one over a list of integers; a normal form lists monomials with their coefficients, and a lemma says it denotes what its polynomial does. A `Fact` holds its weight, its two sides and its proof. Where the goal's difference less the weighted differences of the facts normalizes to a constant that is not negative, the goal holds. It refuses a literal one too strong, a fact read as another, a product's fact left out and a weight of nought, and accepts a chain, a product of two bounds and a contradiction. A fact over naturals is taken as it stands: with each atom widened by `Int/of_nat`, the denotation computes to the fact's own statement, as it does to a goal's.

- **A proof names what is private already.** The witnesses the prover cites stand in modules of `/std/Nat` and `/std/Int` that are not public, and both checkers take the proofs that name them: what a program may name is resolution's to say, and an elaborated term is past it.

- **The lint does not know what the compiler names.** `unused-declaration` starts from what a unit hands out, runs or keeps (`curios-module/src/into_core/lint.rs`), so a private declaration the registry alone names is reported.

## Settled

By the user on 2026-12-13.

- **The elaborator does all of the algebra, and the certifier none.** The elaborator finds a proof and writes it out as a term; the certifier types the term and computes. A law reaches the certifier as a declaration it has checked, and never as a rule.
- **The laws a proof cites are the elaborator's own.** Each is proved once in Curios, in a private module of `/std`, at `Nat` or at `Int`, and is a slot of `SyntaxRegistry`, which the library's build holds to a declaration. No program can name one, so a law is added, restated or dropped with the code that cites it, and a wrong entry writes a term the certifier refuses.
- **The four concepts leave `/std`**, with their witnesses. What the library or an author cites is a lemma of its subject. `Eql/Lawful` and `Ord/Lawful` stay: a type's author writes their witnesses, and generic code takes them.
- **The search stays in the elaborator, untrusted**, and what it finds today is what a proof is written from.

## Open

- **How a proof is written.** By steps, each citing a law that takes several of today's at once; or as one certificate, the facts used with their weights and each side in a small syntax of polynomials, which a theorem among the private laws checks by closed computation. What was read favours the certificate: a step states its two sides, so a proof by steps grows with the square of its facts, where a certificate's grew 2.5 times from eight to sixteen. Steps written by laws stated for the prover are not read: a chain carried by transitivity, a sum cancelled as it is added, an atom spelled as it stands. Reading: the chains of 2, 4, 8 and 16 facts by such steps, beside the table above. A certificate is chosen where they stay past twice its figure at sixteen.
- **What a certificate's theorem rests on, where it is the answer, once the ring leaves conversion.** Its lemmas close their steps by `Eq/refl()` where conversion takes the ring's laws, so `arithmetic/104` writes those by the private laws, by hand, `prove()` citing the theorem itself. And whether an equality is proved by a theorem beside it or as two bounds, which `arithmetic/104` reads for the identities it has the elaborator write.
- **A proof many statements hold**, as the one of `d != 0` above: whether it is written once and named in each, or is short enough written in full.
- **Where the private laws stand**, one module or one to a carrier, and how their slots are grouped in the registry.
- **What the shorter proofs leave of the printed library.** This shortens the proofs and leaves the spelling as it is; that a whole write names what it meets again is [a finding](../surface/000-findings.md) of its own, approved by the user on 2026-12-15, and takes the memory of those tests down without it. Not known: what share of a pass over the text is the text's own size and what the nesting's indentation; whether the format test asks anything of the whole spelling the sharing one would not answer; and whether a proof written over the sides it shares takes the whole spelling back to the images' order. Read once stage 1 lands, by the printed bytes and each of the five tests' looks under both spellings, and with the prover's sides shared in a scratch tree: what is left is filed as a finding of [compilation](../compilation/000-findings.md)'s with its fix, or nothing is.

## Weighed against it

- **The laws as fields of public concepts**, as they stand, or the theorem as the one field of a concept of its own: the prover's vocabulary read by every user of the library as theirs, for a name that looks like an interface.
- **Each law's proof written out at every use**, which names nothing: an induction in each proof, checked again each time, where the size of a proof is what is wrong.
- **The certificate checked by a rule of the certifier**: a checker of arithmetic inside what is trusted, for what an ordinary definition computes.
- **A normal form of coefficients alone**, which costs about half of the certificate's and holds no product.

## Peers

Lean's `omega` writes a term of steps ([`Lean.Elab.Tactic.Omega.Core`](https://lean-lang.org/doc/api/Lean/Elab/Tactic/Omega/Core.html)) from lemmas it keeps apart as "useful for constructing proof expressions, but unlikely to be widely useful, so are inside the `Lean.Omega` namespace" ([`Init.Omega.Int`](https://lean-lang.org/doc/api/Init/Omega/Int.html)), a convention where a private module is a rule; and its library holds a polynomial syntax, its denotation and lemmas over certificates ([`Init.Data.Int.Linear`](https://lean-lang.org/doc/api/Init/Data/Int/Linear.html)). Rocq's `lia` has an oracle outside the kernel return a certificate that is then checked ([Micromega](https://rocq-prover.org/doc/v9.1/refman/addendum/micromega.html)). Chaieb and Nipkow measured the reflected checker one to two orders of magnitude faster than a proof of steps in Isabelle (2008).

## Stages

Restated as the first question under *Open* settles.

1. **The proofs.** The private laws they are written by, and the prover writing them so; the steps of `identity.rs` go with whatever the new proofs do not cite. The lint reads the registry's names as roots.
2. **The four concepts leave.** Their witnesses with them and every slot that names a field of one, the library's citations restated over lemmas of their subjects, and what states them: `documentation/language.md`, the citation [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) prints, and the rejection [A bound that follows from the facts in scope is proved by the elaborator](../../design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md) keeps of a structure per carrier.

## Verification and retirement

A test counts the looks of a chain of 2, 4, 8 and 16 facts and holds the growth from 8 to 16 under three times. Every bound `/std` and the corpus prove is proved still. No public declaration of `/std` is one the compiler's arithmetic alone names. The share of `/std`'s elaboration its proofs take is read after. The bytes `/std` prints at `--stage core-elab` and the peak of each of the five tests that print it are read after, as *Open* states.
