# A report states what was written and where its judgment parted

A refusal shows its reader terms they did not write, and leaves them to find where two types differ. With `let Names() -> Type => List(Str)`, a value of `Option(Names())` refused at `Nat` reads `inferred: Option(List(Str))`; with `let empty() -> Region => Region { 0 }`, `3` checked against `At(empty(), Nat)` reads `expected: At(Region { 0 }, Nat)`; and a missing witness of a dictionary a `let` names reads `wanted: Lawful(Nat, use Same { (a, b) => true })` where the program wrote `use always`. Where the fault lies beneath what was written, both sides are printed whole: `Eq/refl()` at `Eq()(f(a) + f(b), f(c) + f(b))` reads `inferred: Eq(@Nat)(f(a) + f(b), f(a) + f(b))` against `expected: Eq(@Nat)(f(a) + f(b), f(c) + f(b))`, and the reader compares them by eye for the pair the checker refused, `f(a)` against `f(c)`.

**Its next step is a decision, put to the user before any of it is built**: how the pair reaches a report, the first question *Open* names.

## What is wrong today

- **A report reduces what it shows.** Each term a report shows is normalized beneath every head for display (`resolved_for_display`, `curios-elab/src/report.rs`, over `normalize`, `curios-elab/src/reduce.rs`), which keeps a name only where its unfolding stalls (`stalled_unfolding`), reaches an operation of `/sys` no path names (`unwritten_unfolding`), or is a method's call, and unfolds every other: an alias to the type it stands for, a constant to its literal, a dictionary a `let` names to its fields. [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) names what its reader wrote and shows a type as it reduces where its shape is the fault.
- **The reduction is the display's own, and a guess at the checker's.** What conversion compared, and where it stopped, is no part of a refusal: a type mismatch holds the two sides its outermost comparison was handed (`Error::TypeMismatch`, `curios-elab/src/error.rs`), and the display reduces both again by rules of its own.
- **No rule of the display's reads right alone.** Four in the place of `resolved_for_display`'s, each over the report suites of `curios-elab`, `curios-pipeline` and `curios` in a scratch copy: reduced at the head alone, a report shows forms no reader wrote, a closed head's reduction evaluating its arguments; each redex contracted and no name unfolded, a dictionary reads by its name and a mismatch no longer reads as it reduces, `Eq(@Nat)(2 + 3, 6)` for `Eq(@Nat)(5, 6)`; nothing reduced, every term reads as written and in eight reports a side is a call left standing where what it computes is the fault, `Proc/Child/End(Proc/new("greet", []).stdout, Proc/Input)` against `Proc/Input`; and a name kept where its unfolding computes nothing reads an alias refused against its own body's shape as `Names()` against `List(Nat)`.
- **Elaboration holds terms no reader wrote.** An intrinsic type holds its operand in weak-head normal form, so `List(Names())` is `List(List(Str))` before any report; a motive's application is held as a redex, `Eq(((_) => Nat)(b))(…)`; and `written_monad` (`curios-elab/src/resolve.rs`) builds the monads of a missing embedding as a name applied short of its arity, a term of no type, for the printer alone, which any rule that reduces opens.

## How peers answer it

- **Rocq** states both types as written and the pair its unifier stopped on: `The term "t" has type "T" while it is expected to have type "U" (cannot unify "a" and "b")` ([the reference manual's errors](https://rocq-prover.org/doc/v9.1/refman/coq-exnindex.html), [`HoTT_coq_041.v`](https://sources.debian.org/src/coq/8.20.1%2Bdfsg-1/test-suite/bugs/HoTT_coq_041.v)).
- **Agda** reports the pair conversion stopped on with its type, `a != b of type T`, beneath the expression being checked; two variables of one name print alike there ([the agda list, 2010](https://lists.chalmers.se/pipermail/agda/2010/001517.html), [2020](https://lists.chalmers.se/pipermail/agda/2020/011714.html)).
- **GHC** prints types as written and, under `-fprint-expanded-synonyms`, the same types with their synonyms expanded beside them ([the flag's commit](https://mail.haskell.org/pipermail/ghc-commits/2015-July/013973.html), [GHC #15043](https://gitlab.haskell.org/ghc/ghc/issues/15043)).
- **Idris 2** nests the two: `When unifying:` both types, and beneath it `Mismatch between: a and b`, the pair its unifier stopped on ([`Error.idr`](https://github.com/idris-lang/Idris2/blob/main/src/Idris/Error.idr), `WhenUnifying` over `CantConvert`).
- **Lean 4** prints both types whole, and where they read alike turns on explicit arguments along the path where they differ (`addPPExplicitToExposeDiff`, [`Check.lean`](https://github.com/leanprover/lean4/blob/master/src/Lean/Meta/Check.lean)), which its documentation calls "simple heuristics": a search by the display for what the checker found.
- **To adopt:** the sides as written, and the pair the checker stopped on.
- **To avoid:** a second print of both types whole, a pair in a spelling its reader cannot write, and a display that looks for the difference itself.

## What Curios holds that no peer does

- **The judgments name the pair.** Under `--judgments`, both checkers write each judgment of one declaration with its question and its outcome ([`curios-profile`'s *Four questions, three tools*](../../../curios-profile/README.md#four-questions-three-tools)). Of four mismatches read so, the refused root's last refused child, followed down, ends on the pair conversion parted on: `5 ≡ 6` for `Eq()(2 + 3, 6)`, `Str ≡ Nat` for a `Names()` at `List(Nat)`, `a ≡ c` after `f(a) ≡ f(c)` for the sum above. A refused child before the last is a question asked on the way, as a classing asks whether `f(a)` and `f(b)` are one atom.
- **The route is there too.** A name opened on the way is a judgment of outcome `reduced` beside the one that follows it, `List(Str) ≡ List(Nat)` beneath `Names() ≤ List(Nat)`.
- **A printer that declines what no program writes** (`Spelling::declined`, `curios-surface/src/spelling.rs`), so a pair is shown only in a spelling its reader can write.

## Goal

A report states each term as it was written. Where a comparison parted beneath what was written, it states the pair the checker parted on and the names it opened to reach it. Nothing is reduced for display.

## Settled

- **Nothing is reduced for display.** `resolved_for_display` shows the term a refusal holds, in its reader's spelling, and `normalize` goes with the rules that say what a display keeps.
- **The pair is the checker's own**, the one its judgment of the comparison refused, never a reduction made for the report.
- **Which pair.** From the refused comparison, its last refused judgment followed down; of the pairs on that route, the last before an unfolding that stalls, so a pair of two stuck matches of a library's body gives way to the calls that unfolded to them, and a route that ends on the written pair adds no line.
- **The sides stay.** The pair and its route are lines beside `inferred` and `expected`, which a refusal with nothing beneath its written pair reads as it does today.

## Open

- **How the pair reaches a report.** The judgments of `--judgments` are text, written for a stream read outside the compiler, and [`curios-profile`'s *The library emits records, and aggregation is one of its consumers*](../../../curios-profile/README.md#the-library-emits-records-and-aggregation-is-one-of-its-consumers) has nothing in the compiler summarize or compare one, so a report does not read them. Either the refused comparison is asked once more under a listener handed as a `Hearing` is, which keeps the terms of each judgment at the points `judged!` already marks, at the cost of one comparison a refusal and nothing where a program checks; or a refusal carries its pair up from where conversion decides it. A run of conversion already hands up what it says beside a mismatch, taken once as it ends (`Beside`, `Convert::outcome`, `curios-elab/src/convert.rs`), so the pair it ended on costs little there; the route does not come with it, since a problem holds no link to the one that posed it but under a hearing (`Problem::flow`), and *Settled* picks the pair by the route. Recommended: the comparison asked once more, which leaves the path of a verdict as it is and reads pair and route at points that exist. Either way has the table of comparisons to settle: a refusal of two terms alone is remembered and answered again with nothing beside it (`remembered_run`), so the second asking reads past the table, and a pair carried up is kept in it or lost at the second refusal. The second asking has one thing more to settle, that the first may have solved metavariables before it was refused.
- **What a route's line says**: its wording, how many opened names it lists, and what bounds a pair that is itself long.
- **The terms elaboration holds otherwise than written**: whether an intrinsic type keeps its operand as written, a motive's application is held contracted, and a monad a report names is a term of its own type or a form of the report's.
- **The certifier's refusals**, whether its `Mismatch` states its pair the same way.
- **A refusal that is no comparison**: what a missing witness, a rejected candidate and an unsolved argument state beside the term they hold.

## Stages

1. **The pair of a refused comparison, as terms.** Check: a test for each of four shapes reads the pair and the names opened: a sum folded on both sides, an alias opened beneath a former, an atom refused beside a classing's own questions, and two stuck matches giving way to the calls written.
2. **A mismatch states its pair and its route.** Check: the report suites of `curios-elab`, `curios-pipeline` and `curios`, each expectation whose fault lies beneath what was written restated with its pair.
3. **Nothing reduced for display.** `normalize`, `stalled_unfolding` and `unwritten_unfolding` go. Check: each expectation that read a reduct restated as its reader wrote it, a dictionary by the name a `let` gave it and `At(empty(), Nat)` among them, and the fixtures of `curios/src/tests/runtime/diagnostic.rs` restated with their reasons.
4. **The held terms.** What *Open* settles of an intrinsic type's operand, a motive's application and a report's monad. Check: `List(Names())` refused at `Nat` reads as written, and a missing embedding between aliased monads reads them as written with no term short of its arity.

## Verification and retirement

Retired once a mismatch whose fault lies beneath what was written states the pair the checker parted on, and no report shows a reduct made for it. Each stage's check is held by a test, and [A diagnostic spells what its reader can write](../../design/tooling/a-diagnostic-spells-what-its-reader-can-write.md) states the rule in place of the type shown as it reduces.
