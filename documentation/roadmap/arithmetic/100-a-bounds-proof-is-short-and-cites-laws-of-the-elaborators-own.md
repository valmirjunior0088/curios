# A bound's proof is short, and cites laws of the elaborator's own

**What breaks today.** A bound's proof costs more than the square of the facts it is proved from: the elaborator writes every algebraic step as a law applied, and both checkers read each. `/std` pays it at every bound it omits. Proving those bounds is over a quarter of its elaboration, most of that the checking of the proofs the prover wrote, and the declarations that hold one take most of the certifier's time. Instead the proofs are short, and the laws they cite are the elaborator's own: each proved once in Curios, in a private module of `/std`, named by the registry and checked as the library is built. The search stays as it is and the trusted base gains nothing, since the certifier types and computes a proof as any other term.

**Its goal is the cost, and only its largest part.** It takes what makes a bound's proof outgrow its facts, and no smaller saving: a stage that would trim a constant from what is left is no stage of this specification, and what a reading after it shows is left is filed as findings.

**It is the next specification taken, before any other of any area**, decided by the user on 2026-12-15: the proofs the prover writes are nearly all of the library's largest terms, and they grow. Nothing it needs is open: its one open choice is read at the start of stage 1, by the measurement that stage takes. It comes before [The ring's equations and the theory leave the trusted base](104-the-rings-equations-and-the-theory-leave-the-trusted-base.md), which has the elaborator write a proof at every site conversion answers by a law today, and whose identities are proved as this settles.

## What is wrong today

- **A proof's cost outgrows its facts.** The looks of either checker per proof of a chain of facts nearly quadruple from eight facts to sixteen, read in a probe of 20 copies of a chain less the program without them.
- **The closing equation is the cause.** The facts are summed by `le_scale` and `le_add`, and the sum is carried to the goal by an equation between two differences at `Int` (`closed`, `curios-elab/src/entailment/proof.rs`). `identity.rs` proves it by spelling each atom `+1 * x + +0`, three laws an atom, and inserting each into a sorted sum, each step stated under the rest of the sum, so a proof states its sides once a step and grows with the square of its facts.
- **A fact brought into scope multiplies what a declaration holds.** `/std/Vec/set`'s body gained one line, `let kept = List/set/length(v.list, i, x);`, a fact the prover then closes a bound from, and its elaborated text grew a thousandfold; `/std/Nat/Scale/unique` a hundredfold. Nearly all of the library's printed Curios/Core is proofs the prover wrote, so the tests that print the library whole need gigabytes.
- **Four concepts of `/std` are the prover's vocabulary.** `Semiring`, `Ring`, `OrderedSemiring` and `OrderedRing` hold the laws the registry names for the prover; the library cites three outside the proofs of `Int`'s own operations, `add_zero_l`, `sub_cancel` and `le_scale`, and no declaration of the library or of `programs/` is written over any of the four, whose only witnesses are `Nat`'s and `Int`'s. They are concepts so that the compiler names an interface and no theorem, which put what serves the compiler alone in front of every reader of the library.
- **The compiler states the algebra in Rust a second time.** `identity.rs` is code that `proof.rs` alone reads, to write the steps the laws it cites take.

## What was read

In a prototype, by the looks of the elaborator and of the certifier per proof of a chain of 8 and 16 facts:

- **How a proof is written decides its cost.** Steps at `Int`, as today, grow near four times from 8 facts to 16. One certificate checked by a theorem grows about two and a half times, at about half of today's looks at 8 facts, and less again with the theorem cited by its path. Steps at `Nat`, the sum cancelled by a law, double the elaborator's looks at 8 facts; the facts summed by steps and the closing equation by a theorem assumed halve them. Steps written by laws stated for the prover — a chain carried by transitivity, a sum cancelled as it is added, an atom spelled as it stands — were not read.
- **A theorem that checks a certificate is proved in Curios**, in about 160 lines both checkers accept in about a second, with the order in conversion and with it gone. `Poly` is an atom's place, a literal, a sum, a difference or a product; `denote` reads one over a list of integers; a normal form lists monomials with their coefficients, and a lemma says it denotes what its polynomial does. A `Fact` holds its weight, its two sides and its proof. Where the goal's difference less the weighted differences of the facts normalizes to a constant that is not negative, the goal holds. It refuses a literal one too strong, a fact read as another, a product's fact left out and a weight of nought, and accepts a chain, a product of two bounds and a contradiction. A fact over naturals is taken as it stands: with each atom widened by `Int/of_nat`, the denotation computes to the fact's own statement, as it does to a goal's.
- **A proof names what is private already.** The witnesses the prover cites stand in modules of `/std/Nat` and `/std/Int` that are not public, and both checkers take the proofs that name them: what a program may name is resolution's to say, and an elaborated term is past it.
- **The lint does not know what the compiler names.** `unused-declaration` starts from what a unit hands out, runs or keeps (`curios-module/src/into_core/lint.rs`), so a private declaration the registry alone names is reported.

## Settled

By the user on 2026-12-13.

- **The elaborator does all of the algebra, and the certifier none.** The elaborator finds a proof and writes it out as a term; the certifier types the term and computes. A law reaches the certifier as a declaration it has checked, and never as a rule.
- **The laws a proof cites are the elaborator's own.** Each is proved once in Curios, in a private module of `/std`, at `Nat` or at `Int`, and is a slot of `SyntaxRegistry`, which the library's build holds to a declaration. No program can name one, so a law is added, restated or dropped with the code that cites it, and a wrong entry writes a term the certifier refuses.
- **The four concepts leave `/std`**, with their witnesses. What the library or an author cites is a lemma of its subject. `Eql/Lawful` and `Ord/Lawful` stay: a type's author writes their witnesses, and generic code takes them.
- **The search stays in the elaborator, untrusted**, and what it finds today is what a proof is written from.

By the user on 2026-12-15: its goal is the largest part of the cost, and no smaller saving.

## Open

- **How a proof is written**, read at the start of stage 1. By steps, each citing a law that takes several of today's at once, or as one certificate, the facts used with their weights and each side in a small syntax of polynomials, which a theorem among the private laws checks by closed computation. What was read favours the certificate. Reading: the looks per proof of chains of 2, 4, 8 and 16 facts, written by such steps and as a certificate; the certificate is taken where the steps stay past twice its figure at 16.
- **What a certificate's theorem rests on, where it is the answer, once the ring leaves conversion.** Its lemmas close their steps by `Eq/refl()` where conversion takes the ring's laws, so `arithmetic/104` writes those by the private laws, by hand, `prove()` citing the theorem itself.

## Weighed against it

- **The laws as fields of public concepts**, as they stand, or the theorem as the one field of a concept of its own: the prover's vocabulary read by every user of the library as theirs, for a name that looks like an interface.
- **Each law's proof written out at every use**, which names nothing: an induction in each proof, checked again each time, where the size of a proof is what is wrong.
- **The certificate checked by a rule of the certifier**: a checker of arithmetic inside what is trusted, for what an ordinary definition computes.
- **A normal form of coefficients alone**, which costs about half of the certificate's and holds no product.
- **A proof many statements hold written once and named in each**, as the proof of `d != 0` from `0 < d` at each division: a saving at each site past the proof's own size, which the shorter proof takes the most of; what it leaves is read after stage 1, with the rest.

## Peers

Lean's `omega` writes a term of steps ([`Lean.Elab.Tactic.Omega.Core`](https://lean-lang.org/doc/api/Lean/Elab/Tactic/Omega/Core.html)) from lemmas it keeps apart as "useful for constructing proof expressions, but unlikely to be widely useful, so are inside the `Lean.Omega` namespace" ([`Init.Omega.Int`](https://lean-lang.org/doc/api/Init/Omega/Int.html)), a convention where a private module is a rule; and its library holds a polynomial syntax, its denotation and lemmas over certificates ([`Init.Data.Int.Linear`](https://lean-lang.org/doc/api/Init/Data/Int/Linear.html)). Rocq's `lia` has an oracle outside the kernel return a certificate that is then checked ([Micromega](https://rocq-prover.org/doc/v9.1/refman/addendum/micromega.html)). Chaieb and Nipkow measured the reflected checker one to two orders of magnitude faster than a proof of steps in Isabelle (2008).

## Stages

1. **The proofs.** It opens by a sitting of `prelude_build_measurements`, the looks of the library's elaboration and certification, and by the reading of *Open*'s first question, which a measurement of the bench takes and the stage keeps as its record. Then the private laws the chosen form is written by, the prover writing it, the steps of `identity.rs` the new proofs do not cite gone, and the lint reading the registry's names as roots. Check: a test that counts the looks of a chain of 2, 4, 8 and 16 facts and holds the growth from 8 to 16 under three times; every bound `/std` and the corpus prove is proved still; and a second sitting of `prelude_build_measurements`, beside the first.
2. **The four concepts leave.** Their witnesses with them and every slot that names a field of one, the library's citations restated over lemmas of their subjects, and what states them: `documentation/language.md`, the citation [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) prints, and the rejection [A bound that follows from the facts in scope is proved by the elaborator](../../design/arithmetic/a-bound-that-follows-from-the-facts-in-scope-is-proved-by-the-elaborator.md) keeps of a structure per carrier. Check: no public declaration of `/std` is one the compiler's arithmetic alone names.

## Verification and retirement

The two sittings of stage 1 read side by side. The bytes `/std` prints at `--stage core-elab` and the peak of each of the five tests of `curios-prelude` that print it whole are read after, and what the shorter proofs leave of them, of a proof many statements hold, or of the share of the library's elaboration its proofs take, past what [the sharing write](../surface/000-findings.md) answers, is filed as findings with their fixes, or nothing is.
