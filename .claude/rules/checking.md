---
paths:
  - "curios-core/**"
  - "curios-num/**"
  - "curios-analysis/**"
  - "curios-cert/**"
  - "curios-unit/src/certify.rs"
  - "curios-unit/src/certify/**"
  - "curios-elab/**"
  - "curios-erase/**"
  - "curios-surface/src/syntax.rs"
---

# Checking: the trusted base and the elaborator

- The trusted base is `curios-cert`'s dependency closure (`curios-cert/README.md`): the certifier, the layer both checkers share — `curios-core`, `curios-num`, `curios-analysis` — and the foundations beneath them. A rule that can admit a term is designed in its decision — under `documentation/design/soundness/` or `documentation/design/theory/`, or in the README of the crate that implements it — which a change to it must still satisfy; a closed term it admits at `/sys/Bool/False` is a ticket in that part of the soundness board, a directory of `xboard/tickets/<part>/`, filed open before its fix (`xboard/README.md`), and a misjudgment no `False` was built from is a finding.
- Elaboration, typing or conversion also reaches text lowering, erasure, diagnostics and the integration tests. A certifier judgment also reaches `curios-core`'s representation and `standing.rs`, which judges one item.
- Which verdicts of an earlier build a walk keeps, and what it notes of each judgment, is `curios-unit`'s (`curios-unit/src/certify.rs`), believed by every build and no rule of the certifier's: a change there reaches `curios-prelude`'s `the_library_judged_from_nothing_is_what_its_images_hold`, `curios-verdict`'s `believed_tests`, `curios-pipeline`'s `tests::incremental_*` and `documentation/design/soundness/cached-verdicts.md`.
- A shared analysis serves two drivers, `curios-cert`'s `Certifier` and `curios-elab`'s `Context`; change both, and the suites under `curios-analysis/tests/driven/`.
- A step an operation of a carrier takes also reaches the lemma of `/std` that states its defining equation, the grid of `curios-core`'s `reduce::intrinsic::tests::laws`, `curios-analysis`'s conversion chain and what it says may be one (`Pairing`), the rows under `curios/src/tests/laws/`, and `documentation/design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md`. An equation of the ring is no step: it is a lemma, and a search — a bound's proof, a certificate — stays on the elaborator's side.
- `Intrinsic::signature` is what an intrinsic demands and produces; both checkers walk it, `/sys` reads its declaration's types off it, and a new operation is typed by adding a row. A row with a bound takes a pair in `curios/src/tests/numeric/domain.rs`, one call on each side of its edge.
- A numeric carrier or its arithmetic also reaches every constant folder sharing `scalar` (`curios-core`, `curios-anf`, `curios-cps`), `curios-emit`'s fast paths and its `big_emitter` and `flt_emitter`, and for `Flt` the Curios twin of `curios_num::Floating`'s rounding in `/std/Flt/exact`.
- Concepts and witness resolution also reach the surface declarations, the standard library's witnesses and `documentation/language.md`. A derivation (`curios-elab/src/derive.rs`) also reaches the `DerivationSyntax` roster of `curios-surface` with its fill, the concept's `/std` vocabulary, the suites under `curios/src/tests/derive/` and `curios-lower/src/into_core/tests/unused_declaration.rs`.
- What is decided of a declaration, in either checker or in erasure, spends a budget restored for that judgment and reads another declaration only through what it published; a unit's declarations are ordered once, by `curios_core::Declarations::ordered`, and no walk sorts again. A change to one also reaches `documentation/design/compilation/a-declaration-is-a-function-of-what-it-reads.md` and `curios-pipeline`'s `tests::budget`, `tests::order` and `tests::incremental_*`.
- What a fold charges, or a rule by which conversion ends a comparison, also reaches `curios`'s `tests::runaways`, whose fixtures state the budget each program that grows answers inside, and the bench's `runaway_measurements`, taken again where either changes.
- How long a table of the elaborator keeps an answer — a boundary of `Caches`, a footing, a bracket of the scope — also reaches `curios-pipeline`'s `standard::tests`, the audit of `documentation/design/soundness/a-reduction-step-costs-what-it-builds.md`: its parts `…_of_the_library_elaborates_alike_with_no_answer_kept` are run where one changes.
- `curios-elab` takes `curios-cert` as a dev-dependency only, for the tests that put a fixture to both, so the elaborator never reaches the certifier's judgment and the certifier's verdict is a second one.
